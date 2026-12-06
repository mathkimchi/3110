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

(* the model file from --ai, and whether --play gave you the hunter *)
let ai_file = ref None
let play_hunter = ref false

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
  ]

let usage = "game [--time=SECONDS] [--ai=FILE] [--play=hider|hunter]"

(* [ai_player ag] moves the way agent [ag] thinks is best: the mean of its
   policy, without the random noise it trained with *)
let ai_player ag : (module Strategy.S) =
  (module struct
    let decide w e =
      let a = Ppo.mean ag (Ppo.observe w e) in
      Vec2d.{ x = a.(0); y = a.(1) }
  end)

(* [opponent side] plays [side] ("hider" or "hunter"): the --ai model's
   network for it, or the greedy AI if there is no --ai or the model has no
   network for that side *)
let opponent side : (module Strategy.S) =
  match !ai_file with
  | None -> (module Greedy_strategy)
  | Some f -> (
      let w =
        try Weights.load f
        with Sys_error m | Failure m ->
          prerr_endline ("game: " ^ m);
          exit 2
      in
      match if side = "hunter" then w.hunter else w.hider with
      | Some ag -> ai_player ag
      | None ->
          Printf.printf "note: %s has no %s network, so the greedy AI plays it\n%!" f
            side;
          (module Greedy_strategy))

let () =
  Arg.parse speclist
    (fun a -> raise (Arg.Bad ("unexpected argument " ^ a)))
    usage;
  (* loaded before the window opens, so a bad --ai fails right away *)
  let strategies : (module Strategy.S) list =
    if !play_hunter then [ opponent "hider"; (module User_input_strategy) ]
    else [ (module User_input_strategy); opponent "hunter" ]
  in
  (* a fixed-size window (min = max size) never shows up under some tiling
     compositors via xwayland-satellite; resizable windows do *)
  Raylib.set_config_flags Raylib.ConfigFlags.window_resizable;
    Raylib.init_window 662 540 "hideseek";
  Raylib.set_target_fps 60;
  (* Raylib quits on Esc by default; Q matches the old terminal prototype *)
  Raylib.set_exit_key Raylib.Key.Q;
    let sprites = Display.load_sprites () in (*load png images*)
  (* World.default is [ hider 0; hunter 1 ]: the keyboard drives the side
     --play names and [opponent] the other *)
  let g = Game.init ~time_limit:!time_limit World.default strategies in
  loop sprites g g Game.Ongoing;
    Display.unload_sprites sprites; (*asset images*)
  Raylib.close_window ()
