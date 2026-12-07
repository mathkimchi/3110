open Hideseek

let ink = Raylib.Color.create 0 0 128 255 (* navy, like the overlay text *)

(* [draw_centered s st str cx cy] writes [str] in style [st] centered on
   canvas pixel ([cx], [cy]) *)
let draw_centered s st str cx cy =
  let w, h = Display.measure_text s st str in
  Display.draw_text s st str (cx -. (w /. 2.)) (cy -. (h /. 2.)) ink

(* [draw_hud s opponent] writes [opponent] under the time and status in
   the STATS panel, in canvas pixels, in the fonts of [s]. ("M menu" is part
   of the overlay picture.) *)
let draw_hud s opponent =
  Display.draw_text s Display.Body "Opponent:" 64. 316. ink;
  Display.draw_text s Display.Small opponent 64. 350. ink

(* [draw_paused s] writes "Paused" in the middle of the game box *)
let draw_paused s = draw_centered s Display.Title "Paused" 868. 552.

(* one iteration per frame; once the game is over the world stops changing
   and the end popup shows, and while [paused] (P) or [help] (H) shows it
   does not move. [start] is the game as it began, which R (or play again)
   goes back to. [true] if M (or menu) asked for the menu, [false] if the
   window was closed (or quit clicked). [round] is what the STATS panel and
   the end popup say about the round *)
let rec loop ?(help = false) sprites (round : Over.round) start g outcome paused =
  if Raylib.window_should_close () then false
  else begin
    let g, outcome =
      if outcome = Game.Ongoing && not paused && not help then
        Game.step g (Raylib.get_frame_time ())
      else (g, outcome)
    in
    let extra () =
      draw_hud sprites round.opponent;
      if help then Menu.draw_help sprites
      else if outcome <> Game.Ongoing then Over.draw sprites round g outcome
      else if paused then draw_paused sprites
    in
    Display.draw ~extra sprites g outcome;
    (* Raylib reads the keyboard while drawing; the strategies only remember
       their last move for a few frames and their noise, so going back to
       [start] is a fresh round *)
    if Raylib.is_key_pressed Raylib.Key.M then true
    else if Raylib.is_key_pressed Raylib.Key.R then
      loop sprites round start start Game.Ongoing false
    else if Raylib.is_key_pressed Raylib.Key.H then
      loop ~help:(not help) sprites round start g outcome paused
    else if help then loop ~help sprites round start g outcome paused
    else if outcome <> Game.Ongoing then
      match Over.clicked () with
      | Some Over.Play_again -> loop sprites round start start Game.Ongoing false
      | Some Over.Menu -> true
      | Some Over.Quit -> false
      | None -> loop sprites round start g outcome paused
    else
      let paused = paused <> Raylib.is_key_pressed Raylib.Key.P in
      loop sprites round start g outcome paused
  end

(* the menu's starting selections, which the flags change *)
let start =
  ref Menu.{ play_hunter = false; ai = None; map = Auto; time = 20. }

(* how much of its training noise an AI opponent plays with; see
   [opponent] *)
let noise = ref 0.5

let set_time t =
  if t <= 0. then raise (Arg.Bad "--time must be greater than 0");
  start := { !start with time = t }

let speclist =
  [
    ( "--time",
      Arg.Float set_time,
      "SECONDS  start the menu with this time limit (default 20)" );
    ( "--ai",
      Arg.String (fun f -> start := { !start with ai = Some f }),
      "FILE  start the menu with this model saved by train --out as the \
       opponent, e.g. --ai=models/2026-11-27-2000-rounds-seed-42.txt \
       (default: the greedy AI)" );
    ( "--play",
      Arg.Symbol
        ([ "hider"; "hunter" ], fun s -> start := { !start with play_hunter = s = "hunter" }),
      "  start the menu with the side you play (default hider)" );
    ( "--map",
      Arg.Symbol
        ( [ "blocks"; "classic" ],
          fun s -> start := { !start with map = (if s = "classic" then Classic else Blocks) } ),
      "  start the menu with the block map or the original one (default: \
       classic for a model from before blocks, otherwise blocks)" );
    ( "--noise",
      Arg.Float
        (fun x ->
          if Float.is_nan x || x < 0. then raise (Arg.Bad "--noise must be 0 or more");
          noise := x),
      "X  let a model opponent play with X times the exploration noise it \
       trained with; 0 plays its single best move every time (default 0.5)" );
  ]

let usage =
  "game [--time=SECONDS] [--ai=FILE] [--play=hider|hunter] [--map=blocks|classic] [--noise=X]"

(* frames per second the window aims for; the game steps once per frame *)
let fps = 60

let rng = Random.State.make_self_init ()

(* [opponent c model side] plays [side] ("hider" or "hunter"): [model]'s
   network for it, or the greedy AI if there is no model or it has no
   network for that side. The network samples its moves with [!noise] times
   its training noise, carried over between decisions so it sweeps rather
   than shakes, and decides as often as it did in training: every
   [model.repeat] training steps, which is that many times 3 frames *)
let opponent (c : Menu.choices) (model : Weights.t option) side : (module Strategy.S) =
  match model with
  | None -> (module Greedy_strategy)
  | Some w -> (
      match if side = "hunter" then w.hunter else w.hider with
      | Some ag ->
          let period = float w.repeat *. Trainer.dt in
          let player =
            if !noise <= 0. then Trainer.best_player ag
            else Trainer.noisy_player ~scale:!noise ~rho:(Ppo.noise_rho ~dt:period ()) rng ag
          in
          Trainer.repeat ~every:(max 1 (Float.to_int (Float.round (period *. float fps)))) player
      | None ->
          Printf.printf "note: %s has no %s network, so the greedy AI plays it\n%!"
            (Option.value c.ai ~default:"the model") side;
          (module Greedy_strategy))

(* [game_of c model] is the round [c] picks, against [model] *)
let game_of (c : Menu.choices) model =
  (* both maps are [ hider 0; hunter 1 ]: the keyboard drives the side
     [c] names and [opponent] the other *)
  let strategies : (module Strategy.S) list =
    if c.play_hunter then [ opponent c model "hider"; (module User_input_strategy) ]
    else [ (module User_input_strategy); opponent c model "hunter" ]
  in
  let world = if Menu.classic c model then World.classic else World.default in
  Game.init ~time_limit:c.time world strategies

(* [session sprites c] shows the menu starting from [c], then plays the round
   it picks or the showcase; M comes back here with the same picks *)
let rec session sprites c =
  match Menu.run sprites c with
  | None -> ()
  | Some (Menu.Showcase c) -> if Showcase.run sprites then session sprites c
  | Some (Menu.Play (c, model)) ->
      let g = game_of c model in
      let name = Menu.opponent_name c.ai in
      let round =
        Over.
          {
            play_hunter = c.play_hunter;
            opponent = name;
            classic = Menu.classic c model;
            time_limit = c.time;
          }
      in
      if loop sprites round g g Game.Ongoing false then session sprites c

let () =
  Arg.parse speclist
    (fun a -> raise (Arg.Bad ("unexpected argument " ^ a)))
    usage;
  (* a fixed-size window (min = max size) never shows up under some tiling
     compositors via xwayland-satellite; resizable windows do *)
  Raylib.set_config_flags Raylib.ConfigFlags.window_resizable;
  Raylib.init_window 662 540 "hideseek";
  Raylib.set_target_fps fps;
  (* Raylib quits on Esc by default; Q matches the old terminal prototype *)
  Raylib.set_exit_key Raylib.Key.Q;
  let sprites = Display.load_sprites () in (*load png images*)
  if Start.run sprites then session sprites !start;
  Display.unload_sprites sprites; (*asset images*)
  Raylib.close_window ()
