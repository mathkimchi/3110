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

let detour_scale = 100.

let forced_detour w =
  let alive = List.filter (fun (e : Entity.t) -> e.alive) in
  match (alive (World.hiders w), alive (World.hunters w)) with
  | h :: _, u :: _ -> (
      let from = Rect.center (Entity.hitbox u) and to_ = Rect.center (Entity.hitbox h) in
      let around w = Pathfind.distance (Pathfind.for_entity w u) ~from ~to_ in
      match (around w, around (World.with_blocks w [])) with
      | Some blocked, Some open_ -> Float.max 0. (blocked -. open_)
      (* the blocks cut the hunter off completely *)
      | None, Some _ -> infinity
      | _, None -> 0.)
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

(* The decisions of one side, newest first, and [count] of them. [calls]
   counts the steps the side moved in. The newest decision has lasted
   [since] steps before the current one (0 on the step it was made) and
   lasts [hold] more after it; [last] is its move and [noise] its
   exploration noise. [phi] is the path potential when it was made, and
   [pending] whether its path shaping is still to be paid. *)
type log = {
  mutable steps : step list;
  mutable count : int;
  mutable calls : int;
  mutable since : int;
  mutable hold : int;
  mutable last : Strategy.action;
  mutable noise : float array option;
  mutable phi : float;
  mutable pending : bool;
}

let new_log () =
  {
    steps = [];
    count = 0;
    calls = 0;
    since = 0;
    hold = 0;
    last = Strategy.move Vec2d.zero;
    noise = None;
    phi = 0.;
    pending = false;
  }

(* a strategy that decides with [ag] every [repeat] steps and repeats the
   move in between, logging each decision in [log]; [phi w] is the path
   potential of [w] *)
let recorder rng ag ~repeat ~rho ~phi log : (module Strategy.S) =
  (module struct
    let decide w e =
      log.calls <- log.calls + 1;
      if log.hold > 0 then begin
        log.hold <- log.hold - 1;
        log.since <- log.since + 1;
        log.last
      end
      else begin
        let obs = Ppo.observation ag w e in
        let noise = Ppo.next_noise rng ~rho log.noise in
        let act, logp = Ppo.act_with rng ag ~noise obs in
        log.steps <- { obs; act; logp; value = Ppo.value ag obs; reward = 0. } :: log.steps;
        log.count <- log.count + 1;
        log.noise <- Some noise;
        log.since <- 0;
        log.hold <- repeat - 1;
        log.phi <- phi w;
        log.pending <- true;
        log.last <- Ppo.to_action act;
        log.last
      end
  end)

let samples ~step_dt ~bootstrap log =
  let steps = Array.of_list (List.rev log.steps) in
  let adv, ret =
    Ppo.gae ~bootstrap ~gamma:(Ppo.gamma ~dt:step_dt) ~lambda:(Ppo.lambda ~dt:step_dt)
      ~rewards:(Array.map (fun s -> s.reward) steps)
      ~values:(Array.map (fun s -> s.value) steps) ()
  in
  Array.mapi
    (fun i (s : step) ->
      { Ppo.obs = s.obs; act = s.act; logp = s.logp; adv = adv.(i); ret = ret.(i) })
    steps

let play_ppo ?(on_step = fun _ _ -> ()) ?(shield = 0.) ?(detour = 0.) ?(carry = 0.) ?(jitter = 0.)
    ?(path_shaping = 0.) ?(repeat = 1) ?(noise_halflife = 0.) ?rules rng ~time_limit ~hider
    ~hunter w =
  if List.length (World.hiders w) <> 1 || List.length (World.hunters w) <> 1
  then invalid_arg "Trainer.play_ppo: need exactly one hider and one hunter";
  if repeat < 1 then invalid_arg "Trainer.play_ppo: repeat must be at least 1";
  let step_dt = dt *. float repeat in
  let rho = Ppo.noise_rho ~halflife:noise_halflife ~dt:step_dt () in
  (* the path potential of the last world asked about, since both sides
     and the step that follows ask about the same one; [==] because worlds
     hold floats and functions are not compared *)
  let memo = ref None in
  let phi w =
    if path_shaping <= 0. then 0.
    else
      match !memo with
      | Some (w', p) when w' == w -> p
      | _ ->
          let p = path_potential w in
          memo := Some (w, p);
          p
  in
  let side agent =
    let log = new_log () in
    let strat =
      match agent with
      | Some ag -> recorder rng ag ~repeat ~rho ~phi log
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
  let rec go g =
    let before log = (log.calls, log.count) in
    let hider_before = before hider_log and hunter_before = before hunter_log in
    let g, o = Game.step g dt in
    let w' = Game.world g in
    let bonus =
      if o <> Game.Ongoing then 1.
      else
        let shielding = if shield <> 0. && shielded w' then shield else 0. in
        let detouring =
          if detour <> 0. then detour *. Float.min 1. (forced_detour w' /. detour_scale) else 0.
        in
        let carrying = if carry <> 0. && World.carrying w' <> [] then carry else 0. in
        1. +. shielding +. detouring +. carrying
    in
    (* every reward goes to the side's newest decision, discounted by how
       many steps into it it came, so a decision lasting [repeat] steps
       earns what those steps would have earned one at a time *)
    let credit log role (calls_before, count_before) =
      match log.steps with
      | [] -> ()
      | s :: _ ->
          let called = log.calls > calls_before in
          (* a step the side moved in earns survival (and shield) reward if
             the hider lived through it; a step it decided in loses the
             jitter penalty if [jitter] is on *)
          if called then begin
            let survival = if o = Game.Ongoing then bonus *. survival_reward role else 0. in
            let penalty =
              match log.steps with
              | current :: previous :: older :: _ when jitter > 0. && log.count > count_before ->
                  jitter_penalty ~coef:jitter ~older:older.act ~previous:previous.act
                    ~current:current.act ()
              | _ -> 0.
            in
            s.reward <- s.reward +. ((gamma ** float log.since) *. survival) -. penalty
          end;
          (* potential-based shaping (Ng et al. 1999), once a decision is
             over: over its n steps the hunter earns gamma^n * phi' - phi
             for getting closer along the path, the hider the opposite;
             after a catch phi' is 0, since the round is over *)
          if log.pending && ((called && log.hold = 0) || o <> Game.Ongoing) then begin
            log.pending <- false;
            let shaping =
              path_shaping *. (((gamma ** float (log.since + 1)) *. phi w') -. log.phi)
            in
            s.reward <-
              (s.reward +. match role with Entity.Hunter -> shaping | Entity.Hider -> -.shaping)
          end
    in
    credit hider_log Entity.Hider hider_before;
    credit hunter_log Entity.Hunter hunter_before;
    on_step g o;
    if o = Game.Ongoing then go g else (o, start -. Game.time_left g, g)
  in
  let o, secs, final = go g in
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
      hider = samples ~step_dt ~bootstrap:(bootstrap hider World.hiders) hider_log;
      hunter = samples ~step_dt ~bootstrap:(bootstrap hunter World.hunters) hunter_log;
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
  detours : bool;  (** whether to measure forced detours *)
  mutable detoured : int;  (** steps with a finite forced detour above [min_detour] *)
  mutable cut_off : int;  (** steps where the blocks cut the hunter off *)
  mutable detour_sum : float;  (** the total of those finite detours *)
}

let watch ?(detours = false) () =
  {
    rounds = 0;
    steps = 0;
    carrying = 0;
    grabs = 0;
    shielded = 0;
    was_carrying = false;
    detours;
    detoured = 0;
    cut_off = 0;
    detour_sum = 0.;
  }

let start_round w =
  w.rounds <- w.rounds + 1;
  w.was_carrying <- false

(* half a grid cell: shorter detours are rounding in [Pathfind] *)
let min_detour = Pathfind.default_cell /. 2.

let count_step w g _ =
  let c = World.carrying (Game.world g) <> [] in
  w.steps <- w.steps + 1;
  if c then w.carrying <- w.carrying + 1;
  if c && not w.was_carrying then w.grabs <- w.grabs + 1;
  if shielded (Game.world g) then w.shielded <- w.shielded + 1;
  w.was_carrying <- c;
  if w.detours then
    let d = forced_detour (Game.world g) in
    if d = infinity then w.cut_off <- w.cut_off + 1
    else if d > min_detour then begin
      w.detoured <- w.detoured + 1;
      w.detour_sum <- w.detour_sum +. d
    end

let share n w = if w.steps = 0 then 0. else float n /. float w.steps
let carry_rate w = share w.carrying w
let shield_rate w = share w.shielded w
let grabs_per_round w = if w.rounds = 0 then 0. else float w.grabs /. float w.rounds
let detour_rate w = share w.detoured w
let cut_off_rate w = share w.cut_off w
let average_detour w = if w.detoured = 0 then 0. else w.detour_sum /. float w.detoured

let best_player ag : (module Strategy.S) =
  (module struct
    let decide w e = Ppo.best_action ag (Ppo.observation ag w e)
  end)

let noisy_player ?(scale = 1.) ?(rho = 0.) rng ag : (module Strategy.S) =
  (* each entity's noise, by id, so one player can drive several *)
  let noise = Hashtbl.create 2 in
  (module struct
    let decide w (e : Entity.t) =
      let n = Ppo.next_noise rng ~rho (Hashtbl.find_opt noise e.id) in
      Hashtbl.replace noise e.id n;
      let a, _ = Ppo.act_with rng ag ~noise:(Array.map (( *. ) scale) n) (Ppo.observation ag w e) in
      Ppo.to_action a
  end)

let repeat ~every strat : (module Strategy.S) =
  if every < 1 then invalid_arg "Trainer.repeat: every must be at least 1";
  let module S = (val strat : Strategy.S) in
  (* by entity id: the move it last decided and how many more steps it
     lasts *)
  let held = Hashtbl.create 2 in
  (module struct
    let decide w (e : Entity.t) =
      match Hashtbl.find_opt held e.id with
      | Some (left, a) when left > 0 ->
          Hashtbl.replace held e.id (left - 1, a);
          a
      | _ ->
          let a = S.decide w e in
          Hashtbl.replace held e.id (every - 1, a);
          a
  end)
