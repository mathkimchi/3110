(* Game seconds per step, so 20 decisions per second. The discount and GAE
   lambda are set in seconds ([Ppo.halflife], [Ppo.lambda_halflife]), so
   changing dt does not change how far ahead the agents look. *)
let dt = 1. /. 20.

let play ?(on_step = fun _ _ -> ()) g =
  let start = Game.time_left g in
  let rec go g =
    let g, o = Game.step g dt in
    on_step g o;
    if o = Game.Ongoing then go g else (o, start -. Game.time_left g)
  in
  go g

type tally = { hider_wins : int; hunter_wins : int }

let empty = { hider_wins = 0; hunter_wins = 0 }

let record t = function
  | Game.Hiders_win -> { t with hider_wins = t.hider_wins + 1 }
  | Game.Hunters_win -> { t with hunter_wins = t.hunter_wins + 1 }
  | Game.Ongoing -> invalid_arg "Trainer.record: game is still ongoing"

let rounds t = t.hider_wins + t.hunter_wins
let hider_wins t = t.hider_wins
let hunter_wins t = t.hunter_wins
let rate wins t = if rounds t = 0 then 0. else float wins /. float (rounds t)
let hider_rate t = rate t.hider_wins t
let hunter_rate t = rate t.hunter_wins t

(* ---------- PPO rounds ---------- *)

(* Paid each step the hider is still alive afterwards: 1 - gamma to the
   hider, the negative to the hunter. Nothing is paid on the catching step
   or after it, so a hider caught after surviving n steps has return
   (1 - gamma)(1 + gamma + ... + gamma^(n-1)) = 1 - gamma^n
   = 1 - 0.5^(seconds / Ppo.halflife): 0 if caught at once, 0.5 after one
   halflife, toward 1 if never caught. A jitter penalty (off unless
   [play_ppo ~jitter] turns it on) can lower these returns. *)
let survival_reward (role : Entity.role) =
  let r = 1. -. Ppo.gamma ~dt in
  match role with Hider -> r | Hunter -> -.r

(* the suggested --jitter: the largest penalty as a fraction of the
   survival reward *)
let jitter_coef = 0.05

(* [jitter_penalty ~coef ~older ~previous ~current] is the penalty for two
   consecutive changes in movement direction, at most [coef] times the
   survival reward *)
let jitter_penalty ?(coef = jitter_coef) ~older ~previous ~current () =
  let direction a = Vec2d.normalize Vec2d.{ x = a.(0); y = a.(1) } in
  let change a b = Vec2d.dist (direction a) (direction b) ** 2. in
  let first = change older previous in
  let second = change previous current in
  let severity = Float.min 1. (Float.min first second /. 4.) in
  coef *. (1. -. Ppo.gamma ~dt) *. severity

(* [crosses r a b] is whether the segment from [a] to [b] runs through the
   inside of [r] for some positive length (slab clipping on each axis) *)
let crosses (r : Rect.t) (a : Vec2d.t) (b : Vec2d.t) =
  let clip (t0, t1) lo hi p d =
    if d = 0. then if lo < p && p < hi then (t0, t1) else (1., 0.)
    else
      let u = (lo -. p) /. d and v = (hi -. p) /. d in
      (Float.max t0 (Float.min u v), Float.min t1 (Float.max u v))
  in
  let t0, t1 = clip (0., 1.) r.pos.x (r.pos.x +. r.w) a.x (b.x -. a.x) in
  let t0, t1 = clip (t0, t1) r.pos.y (r.pos.y +. r.h) a.y (b.y -. a.y) in
  t0 < t1

let shielded w =
  match (List.filter (fun (e : Entity.t) -> e.alive) (World.hiders w), World.hunters w) with
  | h :: _, hunters ->
      let a = Rect.center (Entity.hitbox h) in
      List.exists
        (fun (u : Entity.t) ->
          u.alive
          &&
          let b = Rect.center (Entity.hitbox u) in
          List.exists (fun r -> crosses r a b) (World.blocks w))
        hunters
  | [], _ -> false

let path_shaping_coef = 0.5

let path_potential w =
  let alive = List.filter (fun (e : Entity.t) -> e.alive) in
  match (alive (World.hiders w), alive (World.hunters w)) with
  | h :: _, u :: _ ->
      let from = Rect.center (Entity.hitbox u) and to_ = Rect.center (Entity.hitbox h) in
      let d =
        match Pathfind.distance (Pathfind.for_entity w u) ~from ~to_ with
        | Some d -> d
        | None -> Vec2d.dist from to_
      in
      -.d /. Ppo.arena
  | _ -> 0.

type experience = { hider : Ppo.sample array; hunter : Ppo.sample array }

(* one decision a PPO side made; [reward] is filled in after the step *)
type step = {
  obs : float array;
  act : float array;
  logp : float;
  value : float;
  mutable reward : float;
}

(* the decisions of one side, newest first *)
type log = { mutable steps : step list; mutable count : int }

let recorder rng ag log : (module Strategy.S) =
  (module struct
    let decide w e =
      let obs = Ppo.observation ag w e in
      let act, logp = Ppo.act rng ag obs in
      log.steps <- { obs; act; logp; value = Ppo.value ag obs; reward = 0. } :: log.steps;
      log.count <- log.count + 1;
      Ppo.to_action act
  end)

let samples ~bootstrap log =
  let steps = Array.of_list (List.rev log.steps) in
  let adv, ret =
    Ppo.gae ~bootstrap ~gamma:(Ppo.gamma ~dt) ~lambda:(Ppo.lambda ~dt)
      ~rewards:(Array.map (fun s -> s.reward) steps)
      ~values:(Array.map (fun s -> s.value) steps) ()
  in
  Array.mapi
    (fun i (s : step) ->
      { Ppo.obs = s.obs; act = s.act; logp = s.logp; adv = adv.(i); ret = ret.(i) })
    steps

let play_ppo ?(on_step = fun _ _ -> ()) ?(shield = 0.) ?(jitter = 0.) ?(path_shaping = 0.) ?rules rng ~time_limit ~hider ~hunter w =
  if List.length (World.hiders w) <> 1 || List.length (World.hunters w) <> 1
  then invalid_arg "Trainer.play_ppo: need exactly one hider and one hunter";
  let side agent =
    let log = { steps = []; count = 0 } in
    let strat =
      match agent with
      | Some ag -> recorder rng ag log
      | None -> (module Greedy_strategy : Strategy.S)
    in
    (log, strat)
  in
  let hider_log, hider_strat = side hider and hunter_log, hunter_strat = side hunter in
  let strategies =
    List.map
      (fun (e : Entity.t) -> match e.role with Hider -> hider_strat | Hunter -> hunter_strat)
      (World.entities w)
  in
  let g = Game.init ?rules ~time_limit w strategies in
  let start = Game.time_left g in
  let gamma = Ppo.gamma ~dt in
  let potential w = if path_shaping > 0. then path_potential w else 0. in
  (* [phi] is [potential] of the world before the step *)
  let rec go g phi =
    let before = (hider_log.count, hunter_log.count) in
    let g, o = Game.step g dt in
    (* potential-based shaping (Ng et al. 1999): the hunter earns
       gamma * phi' - phi for getting closer along the path, the hider the
       opposite; after a catch phi' is 0, since the round is over *)
    let phi' = potential (Game.world g) in
    let shaping = path_shaping *. ((gamma *. phi') -. phi) in
    (* a step the side decided in earns survival (and shield) reward if the
       hider lived through it, minus the jitter penalty if [jitter] is on *)
    let bonus =
      if o = Game.Ongoing && shield <> 0. && shielded (Game.world g)
      then 1. +. shield
      else 1.
    in
    let credit log role count_before =
      match log.steps with
      | s :: _ when log.count > count_before ->
          let survival =
            if o = Game.Ongoing then bonus *. survival_reward role
            else 0.
          in
          let penalty =
            match log.steps with
            | current :: previous :: older :: _ when jitter > 0. ->
                jitter_penalty ~coef:jitter ~older:older.act ~previous:previous.act
                  ~current:current.act ()
            | _ -> 0.
          in
          let shaped = match role with Entity.Hunter -> shaping | Entity.Hider -> -.shaping in
          s.reward <- s.reward +. survival -. penalty +. shaped
      | _ -> ()
    in
    credit hider_log Entity.Hider (fst before);
    credit hunter_log Entity.Hunter (snd before);
    on_step g o;
    if o = Game.Ongoing then go g phi' else (o, start -. Game.time_left g, g)
  in
  let o, secs, final = go g (potential (Game.world g)) in
  (* a catch really ends the round (value 0 after it); running out of time
     only cuts it off, so the value of where the side stopped stands in for
     the rewards it would have kept getting *)
  let bootstrap agent pick =
    match (o, agent) with
    | Game.Hiders_win, Some ag ->
        Ppo.value ag (Ppo.observation ag (Game.world final) (List.hd (pick (Game.world final))))
    | _ -> 0.
  in
  ( o,
    secs,
    {
      hider = samples ~bootstrap:(bootstrap hider World.hiders) hider_log;
      hunter = samples ~bootstrap:(bootstrap hunter World.hunters) hunter_log;
    } )

let check_files ~hider_ppo ~hunter_ppo ~out ~input =
  if (not (hider_ppo || hunter_ppo)) && (out <> None || input <> None) then
    invalid_arg "--out and --in need --hider=ppo or --hunter=ppo"

let speeds = [ 1.; 5.; 20.; infinity ]

let faster s =
  match List.find_opt (fun x -> x > s) speeds with Some x -> x | None -> s

let slower s =
  match List.find_opt (fun x -> x < s) (List.rev speeds) with Some x -> x | None -> s

(* ---------- watching rounds ---------- *)

type watch = {
  mutable rounds : int;
  mutable steps : int;
  mutable carrying : int;
  mutable grabs : int;
  mutable shielded : int;
  mutable was_carrying : bool;
}

let watch () =
  { rounds = 0; steps = 0; carrying = 0; grabs = 0; shielded = 0; was_carrying = false }

let start_round w =
  w.rounds <- w.rounds + 1;
  w.was_carrying <- false

let count_step w g _ =
  let c = World.carrying (Game.world g) <> [] in
  w.steps <- w.steps + 1;
  if c then w.carrying <- w.carrying + 1;
  if c && not w.was_carrying then w.grabs <- w.grabs + 1;
  if shielded (Game.world g) then w.shielded <- w.shielded + 1;
  w.was_carrying <- c

let carry_rate w = if w.steps = 0 then 0. else float w.carrying /. float w.steps
let shield_rate w = if w.steps = 0 then 0. else float w.shielded /. float w.steps
let grabs_per_round w = if w.rounds = 0 then 0. else float w.grabs /. float w.rounds

let best_player ag : (module Strategy.S) =
  (module struct
    let decide w e = Ppo.best_action ag (Ppo.observation ag w e)
  end)
