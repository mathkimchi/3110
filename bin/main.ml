open Hideseek




(* one iteration per frame; once the game is over the world stops changing.
   [start] is the game as it began, which R goes back to *)
let rec loop sprites start g outcome =
  if not (Raylib.window_should_close ()) then begin
    let g, outcome =
      if outcome = Game.Ongoing then Game.step g (Raylib.get_frame_time ())
      else (g, outcome)
    in
    Display.draw sprites g outcome;
    (* Raylib reads the keyboard while drawing; the strategies keep no memory
       between moves, so going back to [start] is a fresh round *)
    if Raylib.is_key_pressed Raylib.Key.R then loop sprites start start Game.Ongoing
    else loop sprites start g outcome
  end

(* seconds the hiders must survive; settable with --time *)
let time_limit = ref 20.

let set_time t =
  if t <= 0. then raise (Arg.Bad "--time must be greater than 0");
  time_limit := t

(* the model file from --ai, whether --play gave you the hunter, and the
   map from --map ([None]: pick one to suit the model) *)
let ai_file = ref None
let play_hunter = ref false
let map = ref None

let speclist =
  [
    ( "--time",
      Arg.Float set_time,
      "SECONDS  how long the hiders must survive to win (default 20)" );
    ( "--ai",
      Arg.String (fun f -> ai_file := Some f),
      "FILE  model saved by train --out to play against, e.g. \
       --ai=models/2026-11-27-2000-rounds-seed-42.txt (default: the greedy AI)" );
    ( "--play",
      Arg.Symbol ([ "hider"; "hunter" ], fun s -> play_hunter := s = "hunter"),
      "  the side you play with the keyboard (default hider)" );
    ( "--map",
      Arg.Symbol ([ "blocks"; "classic" ], fun s -> map := Some (s = "classic")),
      "  the block map or the original one (default: classic for a model from \
       before blocks, otherwise blocks)" );
  ]

let usage = "game [--time=SECONDS] [--ai=FILE] [--play=hider|hunter] [--map=blocks|classic]"

(* the --ai model, loaded before the window opens so a bad file fails right
   away *)
let model () =
  Option.map
    (fun f ->
      try Weights.load f
      with Sys_error m | Failure m ->
        prerr_endline ("game: " ^ m);
        exit 2)
    !ai_file

(* [opponent model side] plays [side] ("hider" or "hunter"): [model]'s
   network for it, or the greedy AI if there is no model or it has no
   network for that side *)
let opponent (model : Weights.t option) side : (module Strategy.S) =
  match model with
  | None -> (module Greedy_strategy)
  | Some w -> (
      match if side = "hunter" then w.hunter else w.hider with
      | Some ag -> Trainer.best_player ag
      | None ->
          Printf.printf "note: %s has no %s network, so the greedy AI plays it\n%!"
            (Option.get !ai_file) side;
          (module Greedy_strategy))

(* a model from before blocks plays the map it learned on unless --map says
   otherwise *)
let classic_map (model : Weights.t option) =
  match (!map, model) with
  | Some c, _ -> c
  | None, None -> false
  | None, Some w ->
      List.exists
        (fun ag -> Ppo.version ag = Ppo.V1)
        (Option.to_list w.hider @ Option.to_list w.hunter)

let () =
  Arg.parse speclist
    (fun a -> raise (Arg.Bad ("unexpected argument " ^ a)))
    usage;
  let model = model () in
  let strategies : (module Strategy.S) list =
    if !play_hunter then [ opponent model "hider"; (module User_input_strategy) ]
    else [ (module User_input_strategy); opponent model "hunter" ]
  in
  let world = if classic_map model then World.classic else World.default in
  (* a fixed-size window (min = max size) never shows up under some tiling
     compositors via xwayland-satellite; resizable windows do *)
  Raylib.set_config_flags Raylib.ConfigFlags.window_resizable;
    Raylib.init_window 662 540 "hideseek";
  Raylib.set_target_fps 60;
  (* Raylib quits on Esc by default; Q matches the old terminal prototype *)
  Raylib.set_exit_key Raylib.Key.Q;
    let sprites = Display.load_sprites () in (*load png images*)
  (* both maps are [ hider 0; hunter 1 ]: the keyboard drives the side
     --play names and [opponent] the other *)
  let g = Game.init ~time_limit:!time_limit world strategies in
  loop sprites g g Game.Ongoing;
    Display.unload_sprites sprites; (*asset images*)
  Raylib.close_window ()
