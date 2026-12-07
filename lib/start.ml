type button =
  | Play
  | Help
  | Quit

let ink = Raylib.Color.create 0 0 128 255 (* navy, like the overlay text *)

(* where the start popup's frame is on the canvas, from Figma *)
let popup = (362., 238.)

(* each button and its rectangle. Figma: the start "Pill button" is at
   (211, 293); help and quit are in the frame "more" at (167, 373), at
   (0, 0) and (143, 0) inside it *)
let buttons =
  [
    (Play, Ui.box popup 211. 293. 178. 56.);
    (Help, Ui.box popup 167. 373. 127. 56.);
    (Quit, Ui.box popup (167. +. 143.) 373. 123. 56.);
  ]

let button_at x y = Ui.find buttons x y

(* [draw_start s] draws the start popup from [s], or says which keys to
   press if [s] has no start picture *)
let draw_start s =
  match Display.popup_picture s Display.Start with
  | Some tex -> Raylib.draw_texture tex 0 0 Raylib.Color.white
  | None ->
      Display.draw_text s Display.Subhead "Enter to start, H for help, Q to quit"
        500. 520. ink

let run s =
  (* the game behind the popup: the default map, never played *)
  let g =
    Game.init ~time_limit:20. World.default
      [ (module Greedy_strategy : Strategy.S); (module Greedy_strategy) ]
  in
  (* one iteration per frame; [help] is whether the help popup shows *)
  let rec loop help =
    if Raylib.window_should_close () then false
    else begin
      Display.draw
        ~extra:(fun () -> if help then Menu.draw_help s else draw_start s)
        s g Game.Ongoing;
      let h_pressed = Raylib.is_key_pressed Raylib.Key.H in
      let enter_pressed =
        Raylib.is_key_pressed Raylib.Key.Enter
        || Raylib.is_key_pressed Raylib.Key.Kp_enter
      in
      if help then loop (not h_pressed)
      else
        match Ui.clicked buttons with
        | Some Play -> true
        | Some Quit -> false
        | Some Help -> loop true
        | None -> if enter_pressed then true else loop h_pressed
    end
  in
  loop false
