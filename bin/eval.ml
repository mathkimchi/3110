(* Scores a saved model without training it and without a window: plays
   --rounds rounds from random start positions, each side played by the
   model's network (its best moves, no exploration noise) or by the greedy
   AI, and prints who won, how long the hider survived and how much it used
   the blocks. *)
open Hideseek

let ai = ref None
let rounds = ref 100
let seed = ref 1
let time_limit = ref 100.
let map = ref None
let rules = ref Rules.current
let chase = ref false

let speclist =
  [
    ("--ai", Arg.String (fun f -> ai := Some f), "FILE  model saved by train --out (default: greedy on both sides)");
    ("--rounds", Arg.Set_int rounds, "N  rounds to play (default 100)");
    ("--seed", Arg.Set_int seed, "N  seed for the start positions (default 1)");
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
  ]

let usage = "eval [--ai=FILE] [--rounds=N] [--seed=N] [--time=SECONDS] [--map=blocks|classic] [--rules=classic|rebalanced|current] [--chase]"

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
  let player pick name : (module Strategy.S) =
    match Option.bind model pick with
    | Some ag ->
        Printf.printf "%s: %s network (V%d%s)\n" name
          (Option.get !ai)
          (match Ppo.version ag with Ppo.V1 -> 1 | Ppo.V2 -> 2 | Ppo.V3 -> 3)
          (if Ppo.grabs ag then ", grabs" else "");
        Trainer.best_player ag
    | None when !chase ->
        Printf.printf "%s: chase (pathfinding)\n" name;
        (module Chase_strategy)
    | None ->
        Printf.printf "%s: greedy\n" name;
        (module Greedy_strategy)
  in
  let hider = player (fun (w : Weights.t) -> w.hider) "hider"
  and hunter = player (fun (w : Weights.t) -> w.hunter) "hunter" in
  let world = Rules.apply !rules (if classic then World.classic else World.default) in
  Printf.printf "map: %s, rules: %s, %d rounds of %g s, seed %d\n%!" (if classic then "classic" else "blocks")
    !rules.name !rounds !time_limit !seed;
  let rng = Random.State.make [| !seed |] in
  let watch = Trainer.watch () in
  (* the hunter's jiggle: steps where it moved, and how many of those went
     against its previous move (a reversal) *)
  let moves = ref 0 and reversals = ref 0 and steps = ref 0 and dist = ref 0. and last = ref None and pos = ref None in
  let hunter_pos g =
    match World.hunters (Game.world g) with (e : Entity.t) :: _ -> Some e.pos | [] -> None
  in
  let track g o =
    Trainer.count_step watch g o;
    match (!pos, hunter_pos g) with
    | Some (p : Vec2d.t), Some q ->
        let d = Vec2d.sub q p in
        pos := Some q;
        incr steps;
        dist := !dist +. Vec2d.len d;
        if Vec2d.len d > 1e-9 then begin
          incr moves;
          (match !last with
          | Some (l : Vec2d.t) when (l.x *. d.x) +. (l.y *. d.y) < 0. -> incr reversals
          | _ -> ());
          last := Some d
        end
    | _, q -> pos := q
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
      let g = Game.init ~rules:!rules ~time_limit:!time_limit w strategies in
      pos := hunter_pos g;
      last := None;
      let o, secs = Trainer.play ~on_step:track g in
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
  let full =
    match World.hunters world with (e : Entity.t) :: _ -> e.speed *. Trainer.dt | [] -> 1.
  in
  Printf.printf
    "hunter: average speed %.0f%% of full, reversed direction on %.1f%% of its moves\n"
    (if !steps = 0 then 0. else 100. *. !dist /. float !steps /. full)
    (if !moves = 0 then 0. else 100. *. float !reversals /. float !moves)
