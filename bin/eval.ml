(* Scores a saved model without training it and without a window: plays
   --rounds rounds from random start positions, each side played by the
   model's network (its best moves, or with --noise some of its exploration
   noise) or by the greedy AI, and prints who won, how long the hider
   survived, how much it used the blocks and how smoothly each side
   moved. *)
open Hideseek

let ai = ref None
let rounds = ref 100
let seed = ref 1
let time_limit = ref 100.
let map = ref None
let rules = ref Rules.current
let chase = ref false
let noise = ref 0.
let noise_halflife = ref Ppo.noise_halflife
let repeat = ref None
let hunter_speed = ref None

let nonneg name r =
  Arg.Float
    (fun x ->
      if Float.is_nan x || x < 0. then raise (Arg.Bad (name ^ " must be 0 or more"));
      r := x)

let speclist =
  [
    ("--ai", Arg.String (fun f -> ai := Some f), "FILE  model saved by train --out (default: greedy on both sides)");
    ("--rounds", Arg.Set_int rounds, "N  rounds to play (default 100)");
    ("--seed", Arg.Set_int seed, "N  seed for the start positions and the noise (default 1)");
    ("--time", Arg.Set_float time_limit, "SECONDS  round length (default 100)");
    ( "--map",
      Arg.Symbol ([ "blocks"; "classic" ], fun s -> map := Some (s = "classic")),
      "  map to play (default: classic for a model from before blocks, otherwise blocks)" );
    ( "--rules",
      Arg.Symbol
        ( List.map (fun (r : Rules.t) -> r.name) Rules.all,
          fun n -> rules := Option.get (Rules.of_name n) ),
      "  rules to play by (default current; see Rules)" );
    ( "--chase",
      Arg.Set chase,
      "  play a side the model has no network for with Chase_strategy (a hunter \
       that paths around walls) instead of the greedy AI" );
    ( "--noise",
      nonneg "--noise" noise,
      "X  play the networks with X times their exploration noise (default 0: \
       best moves; 1 is as in training)" );
    ( "--noise-halflife",
      nonneg "--noise-halflife" noise_halflife,
      "S  with --noise, how long the noise takes to forget half of itself \
       (default 0.5; 0: fresh every decision, as before)" );
    ( "--hunter-speed",
      Arg.Float
        (fun x ->
          if Float.is_nan x || x <= 0. then raise (Arg.Bad "--hunter-speed must be greater than 0");
          hunter_speed := Some x),
      "X  hunter speed instead of the rules' (hider speed is 120)" );
    ( "--repeat",
      Arg.Int
        (fun n ->
          if n < 1 then raise (Arg.Bad "--repeat must be at least 1");
          repeat := Some n),
      "N  networks decide every N steps (default: the model's)" );
  ]

let usage =
  "eval [--ai=FILE] [--rounds=N] [--seed=N] [--time=SECONDS] [--map=blocks|classic] \
   [--rules=classic|rebalanced|current|boxes|fair] [--chase] [--noise=X] [--noise-halflife=S] \
   [--repeat=N] [--hunter-speed=X]"

(* within this distance of the hider (center to center) the hunter is
   "near" it, for the hovering stat *)
let near = 80.

(* how one entity (by its index in [World.entities]) moved: steps watched,
   steps it moved in, how many of those reversed its previous move, the
   distance it covered, and near the hider: steps and slow steps (under
   half its full speed) *)
type motion = {
  mutable steps : int;
  mutable moves : int;
  mutable reversals : int;
  mutable dist : float;
  mutable near_steps : int;
  mutable near_slow : int;
  mutable last : Vec2d.t option;
  mutable pos : Vec2d.t option;
}

let motion () =
  { steps = 0; moves = 0; reversals = 0; dist = 0.; near_steps = 0; near_slow = 0; last = None; pos = None }

let center (e : Entity.t) = Rect.center (Entity.hitbox e)

(* counts the step that took [m]'s entity to [e]; [hider] is the hider's
   center before the step, if it was alive *)
let track m ~full (e : Entity.t) hider =
  (match m.pos with
  | Some (p : Vec2d.t) when e.alive ->
      let d = Vec2d.sub e.pos p in
      m.steps <- m.steps + 1;
      m.dist <- m.dist +. Vec2d.len d;
      (match hider with
      | Some h when e.role = Entity.Hunter && Vec2d.dist (Vec2d.add p (Vec2d.sub (center e) e.pos)) h < near ->
          m.near_steps <- m.near_steps + 1;
          if Vec2d.len d < 0.5 *. full then m.near_slow <- m.near_slow + 1
      | _ -> ());
      if Vec2d.len d > 1e-9 then begin
        m.moves <- m.moves + 1;
        (match m.last with
        | Some (l : Vec2d.t) when (l.x *. d.x) +. (l.y *. d.y) < 0. -> m.reversals <- m.reversals + 1
        | _ -> ());
        m.last <- Some d
      end
  | _ -> ());
  m.pos <- Some e.pos

let pct a b = if b = 0 then 0. else 100. *. float a /. float b

let () =
  Arg.parse speclist (fun a -> raise (Arg.Bad ("unexpected argument " ^ a))) usage;
  if !rounds <= 0 || !time_limit <= 0. then (prerr_endline usage; exit 2);
  let model =
    Option.map
      (fun f ->
        try Weights.load f
        with Sys_error m | Failure m ->
          prerr_endline ("eval: " ^ m);
          exit 2)
      !ai
  in
  let agents = match model with None -> [] | Some w -> Option.to_list w.hider @ Option.to_list w.hunter in
  let classic =
    match !map with
    | Some c -> c
    | None -> List.exists (fun ag -> Ppo.version ag = Ppo.V1) agents
  in
  let repeat =
    match (!repeat, model) with Some n, _ -> n | None, Some w -> w.repeat | None, None -> 1
  in
  let rng = Random.State.make [| !seed |] in
  (* the noise gets its own generator, so the start positions are the same
     with or without it *)
  let noise_rng = Random.State.make [| !seed; 1 |] in
  let player pick name : (module Strategy.S) =
    match Option.bind model pick with
    | Some ag ->
        Printf.printf "%s: %s network (V%d%s)\n" name
          (Option.get !ai)
          (Ppo.rank (Ppo.version ag))
          (if Ppo.grabs ag then ", grabs" else "");
        Trainer.repeat ~every:repeat
          (if !noise > 0. then
             Trainer.noisy_player ~scale:!noise
               ~rho:(Ppo.noise_rho ~halflife:!noise_halflife ~dt:(float repeat *. Trainer.dt) ())
               noise_rng ag
           else Trainer.best_player ag)
    | None when !chase ->
        Printf.printf "%s: chase (pathfinding)\n" name;
        (module Chase_strategy)
    | None ->
        Printf.printf "%s: greedy\n" name;
        (module Greedy_strategy)
  in
  let hider = player (fun (w : Weights.t) -> w.hider) "hider"
  and hunter = player (fun (w : Weights.t) -> w.hunter) "hunter" in
  (* --hunter-speed overrides the rules' hunter speed, whatever order the flags came in *)
  let rules = ref (match !hunter_speed with Some s -> { !rules with hunter_speed = s } | None -> !rules) in
  let world = Rules.apply !rules (if classic then World.classic else World.default) in
  Printf.printf
    "map: %s, rules: %s (hunter %g, hider %g), %d rounds of %g s, seed %d, networks decide every %d steps%s\n%!"
    (if classic then "classic" else "blocks")
    !rules.name !rules.hunter_speed !rules.hider_speed !rounds !time_limit !seed repeat
    (if !noise > 0. then Printf.sprintf ", noise x%g (halflife %g s)" !noise !noise_halflife
     else ", best moves");
  let watch = Trainer.watch ~detours:true () in
  let entities = World.entities world in
  let motions = List.map (fun _ -> motion ()) entities in
  let hider_center w =
    match World.hiders w with (h : Entity.t) :: _ when h.alive -> Some (center h) | _ -> None
  in
  let before = ref None in
  let on_step g o =
    Trainer.count_step watch g o;
    let w = Game.world g in
    List.iter2
      (fun m (e : Entity.t) -> track m ~full:(e.speed *. Trainer.dt) e !before)
      motions (World.entities w);
    before := hider_center w
  in
  let rec go i tally total =
    if i > !rounds then (tally, total)
    else
      let w = Spawn.randomize rng world in
      let strategies =
        List.map
          (fun (e : Entity.t) -> match e.role with Hider -> hider | Hunter -> hunter)
          (World.entities w)
      in
      Trainer.start_round watch;
      List.iter2 (fun m (e : Entity.t) -> m.pos <- Some e.pos; m.last <- None) motions (World.entities w);
      before := hider_center w;
      let g = Game.init ~rules:!rules ~time_limit:!time_limit w strategies in
      let o, secs = Trainer.play ~on_step g in
      go (i + 1) (Trainer.record tally o) (total +. secs)
  in
  let tally, total = go 1 Trainer.empty 0. in
  Printf.printf
    "hiders won %d/%d (%.1f%%) | average survival %.2f s | carrying %.1f%% of steps | %.2f grabs per round | shielded %.1f%% of steps\n"
    (Trainer.hider_wins tally) (Trainer.rounds tally)
    (100. *. Trainer.hider_rate tally)
    (total /. float (Trainer.rounds tally))
    (100. *. Trainer.carry_rate watch)
    (Trainer.grabs_per_round watch)
    (100. *. Trainer.shield_rate watch);
  Printf.printf
    "blocks forced the hunter into a detour on %.1f%% of steps (%.0f units on average) and cut it off on %.1f%%\n"
    (100. *. Trainer.detour_rate watch) (Trainer.average_detour watch)
    (100. *. Trainer.cut_off_rate watch);
  List.iter2
    (fun (e : Entity.t) m ->
      let full = e.speed *. Trainer.dt in
      Printf.printf "%s: average speed %.0f%% of full, reversed direction on %.1f%% of its moves%s\n"
        (match e.role with Hider -> "hider" | Hunter -> "hunter")
        (if m.steps = 0 then 0. else 100. *. m.dist /. float m.steps /. full)
        (pct m.reversals m.moves)
        (if e.role = Entity.Hunter then
           Printf.sprintf ", under half speed on %.1f%% of %d steps within %g of the hider"
             (pct m.near_slow m.near_steps) m.near_steps near
         else ""))
    entities motions
