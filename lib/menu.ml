type map =
  | Auto
  | Blocks
  | Classic

type choices = {
  play_hunter : bool;
  ai : string option;
  map : map;
  time : float;
}

(* [before_blocks w] is whether a network in [w] is V1, which learned the
   classic map and cannot see blocks *)
let before_blocks (w : Weights.t) =
  List.exists
    (fun ag -> Ppo.version ag = Ppo.V1)
    (Option.to_list w.hider @ Option.to_list w.hunter)

let classic c model =
  match (c.map, model) with
  | Classic, _ -> true
  | Blocks, _ | Auto, None -> false
  | Auto, Some w -> before_blocks w

(* an opponent to pick: its model file ([None]: greedy), its button label
   and its model, or why it could not be loaded *)
type opponent = {
  file : string option;
  label : string;
  model : (Weights.t option, string) result;
}

(* [load f] is the opponent saved in model file [f] *)
let load f =
  let name = Filename.remove_extension (Filename.basename f) in
  match Weights.load f with
  | w ->
      let label = if before_blocks w then name ^ " (classic)" else name in
      { file = Some f; label; model = Ok (Some w) }
  | exception (Sys_error m | Failure m) ->
      { file = Some f; label = name ^ " (broken)"; model = Error m }

(* [opponents extra] is the greedy AI, then every models/*.txt, then [extra]
   if it is a file not already listed *)
let opponents extra =
  let files =
    if Sys.file_exists "models" && Sys.is_directory "models" then
      Sys.readdir "models" |> Array.to_list
      |> List.filter (fun f -> Filename.check_suffix f ".txt")
      |> List.sort compare
      |> List.map (Filename.concat "models")
    else []
  in
  let files =
    match extra with
    | Some f when not (List.mem f files) -> files @ [ f ]
    | _ -> files
  in
  { file = None; label = "Greedy"; model = Ok None } :: List.map load files

(* what a button does *)
type button =
  | Side of bool  (** play the hunter or not *)
  | Opponent of opponent
  | Map of map
  | Time of float
  | Start

let times = [ 20.; 60.; 100. ]
let ink = Raylib.Color.create 0 0 128 255 (* navy, like the overlay text *)
let error_color = Raylib.Color.create 192 48 48 255
let fade = Raylib.Color.create 255 255 255 210

(* the game box of overlay.png in canvas pixels, and where buttons go in it *)
let box_x = 468.
let box_y = 152.
let box_size = 800.
let label_x = 500.
let buttons_x = 660.
let buttons_right = 1240.
let button_h = 40.
let gap = 12.
let font = 20

(* [text s x y size c] writes [s] at canvas pixel ([x], [y]). *)
let text s x y size c =
  Raylib.draw_text s (int_of_float x) (int_of_float y) size c

(* [rows opps c] is each row of the menu: its title and its buttons, each
   with its label and whether it is selected in [c] *)
let rows opps c =
  [
    ( "You play",
      [ (Side false, "Hider", not c.play_hunter); (Side true, "Hunter", c.play_hunter) ]
    );
    ( "Opponent",
      List.map (fun o -> (Opponent o, o.label, o.file = c.ai)) opps );
    ( "Map",
      List.map
        (fun (m, l) -> (Map m, l, c.map = m))
        [ (Auto, "Auto"); (Blocks, "Blocks"); (Classic, "Classic") ] );
    ( "Time",
      List.map (fun t -> (Time t, Printf.sprintf "%g s" t, c.time = t)) times );
  ]

(* [layout opps c] places every button: its action, label, whether it is
   selected, and its rectangle in canvas pixels; also the row titles and
   their heights. Buttons that do not fit on a line wrap to the next. *)
let layout opps c =
  let y = ref (box_y +. 50.) in
  let titles = ref [] in
  let buttons =
    List.concat_map
      (fun (title, bs) ->
        titles := (title, !y) :: !titles;
        let x = ref buttons_x in
        let placed =
          List.map
            (fun (b, label, on) ->
              let w = float (Raylib.measure_text label font) +. 32. in
              if !x > buttons_x && !x +. w > buttons_right then begin
                x := buttons_x;
                y := !y +. button_h +. gap
              end;
              let r = Raylib.Rectangle.create !x !y w button_h in
              x := !x +. w +. gap;
              (b, label, on, r))
            bs
        in
        y := !y +. button_h +. (2. *. gap) +. 8.;
        placed)
      (rows opps c)
  in
  let start = Raylib.Rectangle.create buttons_x (!y +. 10.) 160. 52. in
  (buttons @ [ (Start, "Start", true, start) ], List.rev !titles)

(* [draw_button label on r] draws a rounded button, filled navy if [on] *)
let draw_button label on r =
  Raylib.draw_rectangle_rounded r 0.5 8 (if on then ink else Raylib.Color.white);
  Raylib.draw_rectangle_rounded_lines_ex r 0.5 8 2. ink;
  let w = float (Raylib.measure_text label font) in
  text label
    (Raylib.Rectangle.x r +. ((Raylib.Rectangle.width r -. w) /. 2.))
    (Raylib.Rectangle.y r +. ((Raylib.Rectangle.height r -. float font) /. 2.))
    font
    (if on then Raylib.Color.white else ink)

(* [draw_menu buttons titles error] fades the map behind it, then draws the
   row titles, buttons and [error], if any *)
let draw_menu buttons titles error =
  Raylib.draw_rectangle_rec (Raylib.Rectangle.create box_x box_y box_size box_size) fade;
  List.iter (fun (t, y) -> text t label_x (y +. 10.) font ink) titles;
  List.iter (fun (_, label, on, r) -> draw_button label on r) buttons;
  Option.iter
    (fun m ->
      let _, _, _, r = List.nth buttons (List.length buttons - 1) in
      text m label_x (Raylib.Rectangle.y r +. 72.) font error_color)
    error;
  text "Enter or Start to play, H for help, Q to quit" label_x
    (box_y +. box_size -. 40.) font ink

(* the help: each line's indent from [label_x], its text, and whether it is
   a heading; [None] is a blank line *)
let help_lines =
  [
    Some (0., "How to play", true);
    None;
    Some (0., "Hider (cactus): stay away from the hunter", false);
    Some (24., "until the time runs out.", false);
    Some (0., "Hunter (camel): touch the hider before", false);
    Some (24., "the time runs out.", false);
    None;
    Some (0., "Keys", true);
    None;
  ]

(* each key and what it does, one line per row *)
let help_keys =
  [
    ("W A S D / arrows", [ "move" ]);
    ("Space (hold)", [ "hider: grab a block next to you"; "and carry it as a shield" ]);
    ("P", [ "pause / resume" ]);
    ("R", [ "restart the round" ]);
    ("M", [ "back to the menu" ]);
    ("H", [ "show / hide this help" ]);
    ("Q", [ "quit" ]);
  ]

let draw_help () =
  Raylib.draw_rectangle_rec
    (Raylib.Rectangle.create box_x box_y box_size box_size)
    (Raylib.Color.create 255 255 255 235);
  let y = ref (box_y +. 40.) in
  List.iter
    (function
      | None -> y := !y +. 14.
      | Some (indent, s, heading) ->
          let size = if heading then 36 else font in
          text s (label_x +. indent) !y size ink;
          y := !y +. float size +. 12.)
    help_lines;
  List.iter
    (fun (key, lines) ->
      text key label_x !y font ink;
      List.iter
        (fun l ->
          text l (label_x +. 260.) !y font ink;
          y := !y +. 32.)
        lines)
    help_keys;
  text "H to close" label_x (box_y +. box_size -. 40.) font ink

(* [model_of opps c] is the loaded model of [c.ai] *)
let model_of opps c =
  match List.find_opt (fun o -> o.file = c.ai) opps with
  | Some { model = Ok m; _ } -> m
  | _ -> None

(* [preview opps c] is a game that is never played, to show the map
   [c] picks behind the menu *)
let preview opps c =
  let world = if classic c (model_of opps c) then World.classic else World.default in
  Game.init ~time_limit:c.time world
    [ (module Greedy_strategy : Strategy.S); (module Greedy_strategy) ]

let run sprites start =
  let opps = opponents start.ai in
  (* a start model that cannot be loaded falls back to greedy, with its error *)
  let start, error =
    match List.find_opt (fun o -> o.file = start.ai) opps with
    | Some { model = Error m; file = Some f; _ } ->
        ({ start with ai = None }, Some (Printf.sprintf "cannot load %s: %s" f m))
    | _ -> (start, None)
  in
  let rec loop ?(help = false) c error =
    if Raylib.window_should_close () then None
    else begin
      let buttons, titles = layout opps c in
      Display.draw
        ~extra:(fun () ->
          if help then draw_help () else draw_menu buttons titles error)
        sprites (preview opps c) Game.Ongoing;
      let help_pressed = Raylib.is_key_pressed Raylib.Key.H in
      if help then loop ~help:(not help_pressed) c error
      else if help_pressed then loop ~help:true c error
      else
      let clicked =
        if Raylib.is_mouse_button_pressed Raylib.MouseButton.Left then
          let p = Display.to_canvas (Raylib.get_mouse_position ()) in
          List.find_map
            (fun (b, _, _, r) ->
              if Raylib.check_collision_point_rec p r then Some b else None)
            buttons
        else None
      in
      let start_pressed =
        Raylib.is_key_pressed Raylib.Key.Enter
        || Raylib.is_key_pressed Raylib.Key.Kp_enter
      in
      match clicked with
      | _ when start_pressed -> Some (c, model_of opps c)
      | Some Start -> Some (c, model_of opps c)
      | Some (Side h) -> loop { c with play_hunter = h } error
      | Some (Map m) -> loop { c with map = m } error
      | Some (Time t) -> loop { c with time = t } error
      | Some (Opponent { model = Error m; file; _ }) ->
          let f = Option.value file ~default:"" in
          loop c (Some (Printf.sprintf "cannot load %s: %s" f m))
      | Some (Opponent o) -> loop { c with ai = o.file } None
      | None -> loop c error
    end
  in
  loop start error
