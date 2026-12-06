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

let speclist =
  [
    ("--ai", Arg.String (fun f -> ai := Some f), "FILE  model saved by train --out (default: greedy on both sides)");
    ("--rounds", Arg.Set_int rounds, "N  rounds to play (default 100)");
    ("--seed", Arg.Set_int seed, "N  seed for the start positions (default 1)");
    ("--time", Arg.Set_float time_limit, "SECONDS  round length (default 100)");
    ( "--map",
      Arg.Symbol ([ "blocks"; "classic" ], fun s -> map := Some (s = "classic")),
      "  map to play (default: classic for a model from before blocks, otherwise blocks)" );
  ]

let usage = "eval [--ai=FILE] [--rounds=N] [--seed=N] [--time=SECONDS] [--map=blocks|classic]"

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
          (if Ppo.version ag = Ppo.V1 then 1 else 2)
          (if Ppo.grabs ag then ", grabs" else "");
        Trainer.best_player ag
    | None ->
        Printf.printf "%s: greedy\n" name;
        (module Greedy_strategy)
  in
  let hider = player (fun (w : Weights.t) -> w.hider) "hider"
  and hunter = player (fun (w : Weights.t) -> w.hunter) "hunter" in
  let world = if classic then World.classic else World.default in
  Printf.printf "map: %s, %d rounds of %g s, seed %d\n%!" (if classic then "classic" else "blocks")
    !rounds !time_limit !seed;
  let rng = Random.State.make [| !seed |] in
  let watch = Trainer.watch () in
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
      let o, secs =
        Trainer.play ~on_step:(Trainer.count_step watch) (Game.init ~time_limit:!time_limit w strategies)
      in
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
    (100. *. Trainer.shield_rate watch)
