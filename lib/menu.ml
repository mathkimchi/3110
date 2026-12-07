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

(* the models we ship, oldest (least trained) first, by file name without
   its folder or extension, each with the name the menu and the STATS panel
   give it: the higher the level, the newer and smarter *)
let levels =
  [
    ("2026-11-27-2000-rounds-seed-42", "Lv 1: First AI (classic)");
    ("blocks-rebalance-ppo-vs-ppo", "Lv 2: Runner");
    ("blocks-throttle", "Lv 3: Speed control");
    ("blocks-waypoint", "Lv 4: Pathfinder");
    ("blocks-smooth", "Lv 5: Smartest (newest)");
  ]

let greedy_name = "Greedy (no training)"
let base f = Filename.remove_extension (Filename.basename f)

let opponent_name = function
  | None -> greedy_name
  | Some f -> Option.value (List.assoc_opt (base f) levels) ~default:(base f)

(* [rank f] is where model file [f] goes in the list: the shipped ones by
   level, then any other in name order *)
let rank f =
  let rec find i = function
    | [] -> (List.length levels, base f)
    | (n, _) :: rest -> if n = base f then (i, "") else find (i + 1) rest
  in
  find 0 levels

(* [load f] is the opponent saved in model file [f] *)
let load f =
  let name = opponent_name (Some f) in
  let known = List.mem_assoc (base f) levels in
  match Weights.load f with
  | w ->
      let label = if before_blocks w && not known then name ^ " (classic)" else name in
      { file = Some f; label; model = Ok (Some w) }
  | exception (Sys_error m | Failure m) ->
      { file = Some f; label = name ^ " (broken)"; model = Error m }

(* [opponents extra] is the greedy AI, then every models/*.txt from the
   least to the most trained (see [rank]), then [extra] if it is a file not
   already listed *)
let opponents extra =
  let files =
    if Sys.file_exists "models" && Sys.is_directory "models" then
      Sys.readdir "models" |> Array.to_list
      |> List.filter (fun f -> Filename.check_suffix f ".txt")
      |> List.map (Filename.concat "models")
      |> List.sort (fun a b -> compare (rank a) (rank b))
    else []
  in
  let files =
    match extra with
    | Some f when not (List.mem f files) -> files @ [ f ]
    | _ -> files
  in
  { file = None; label = greedy_name; model = Ok None } :: List.map load files

(* what a button does *)
type button =
  | Side of bool  (** play the hunter or not *)
  | Opponent of opponent
  | Map of map
  | Time of float
  | Watch  (** the showcase of how the AI learned *)
  | Start

type result =
  | Play of choices * Weights.t option
  | Showcase of choices

let times = [ 20.; 60.; 100. ]
let ink = Raylib.Color.create 0 0 128 255 (* navy, like the overlay text *)
let error_color = Raylib.Color.create 168 40 40 255 (* error-ink, #A82828 *)

(* the game box of overlay.png in canvas pixels, and where the help text
   goes in it *)
let box_x = 468.
let box_y = 152.
let box_size = 800.
let label_x = 500.
let font = 20

(* where the game setup popup's frame is on the canvas, from Figma *)
let popup = (242., 55.)

(* Figma: the settings are at (40, 480) in the popup. In them, the rows
   are at y = 0 (opponent), 216 (map) and 310 (time), each with its label
   at x = 0 and its chips from x = 144, at most 616 wide *)
let options_x = 40. +. 144.
let options_w = 616.
let opponent_y = 480.
let map_y = 480. +. 216.
let time_y = 480. +. 310.

(* [text s x y size c] writes [s] at canvas pixel ([x], [y]). *)
let text s x y size c =
  Raylib.draw_text s (int_of_float x) (int_of_float y) size c

(* [rows opps c] is each row of chips: its y in the popup, then its
   buttons, each with its label and whether it is selected in [c] *)
let rows opps c =
  [
    (opponent_y, List.map (fun o -> (Opponent o, o.label, o.file = c.ai)) opps);
    ( map_y,
      List.map
        (fun (m, l) -> (Map m, l, c.map = m))
        [ (Auto, "Auto"); (Blocks, "Blocks"); (Classic, "Classic") ] );
    (time_y, List.map (fun t -> (Time t, Printf.sprintf "%g s" t, c.time = t)) times);
  ]

(* the showcase chip: at the right end of the time row, which its few
   short chips leave free *)
let watch_label = "Watch the AI learn (W)"

let watch_chip s =
  let px, py = popup in
  let w = Chip.width (Chip.text_width s) watch_label in
  ( Watch,
    watch_label,
    false,
    Rect.{ pos = Vec2d.{ x = px +. options_x +. options_w -. w; y = py +. time_y }; w; h = Chip.height } )

(* [layout s opps c] is every button of the menu: its action, its label,
   whether it is selected in [c], and its rectangle in canvas pixels. The
   side tiles and start are where the popup picture draws them (Figma: the
   tiles at (124, 60) and (436, 60), start at (331, 849)); the chips are as
   wide as their labels in the fonts of [s] and wrap onto more lines *)
let layout s opps c =
  let px, py = popup in
  let chips (y, row) =
    let rects =
      Chip.flow ~text_w:(Chip.text_width s) ~x:(px +. options_x) ~y:(py +. y)
        ~max_w:options_w
        (List.map (fun (_, label, _) -> label) row)
    in
    List.map2 (fun (b, label, on) r -> (b, label, on, r)) row rects
  in
  [
    (Side false, "cactus (A)", not c.play_hunter, Ui.box popup 124. 60. 280. 372.);
    (Side true, "camel (D)", c.play_hunter, Ui.box popup (124. +. 312.) 60. 280. 372.);
  ]
  @ List.concat_map chips (rows opps c)
  @ [ watch_chip s ]
  @ [ (Start, "Enter: start", true, Ui.box popup 331. 849. 178. 56.) ]

(* [draw_fallback s buttons] is the popup without its picture: the dim, the
   row labels, and the side tiles and start as chips in the middle of where
   their pictures would be *)
let draw_fallback s buttons =
  let px, py = popup in
  Raylib.draw_rectangle 0 0 1324 1080 (Raylib.Color.create 74 74 120 140);
  List.iter
    (fun (label, y) ->
      Display.draw_text s Display.Label label (px +. 40.) (py +. y +. 7.) ink)
    [ ("OPPONENT", opponent_y); ("MAP", map_y); ("TIME", time_y) ];
  List.iter
    (fun (b, label, on, (r : Rect.t)) ->
      match b with
      | Side _ | Start ->
          let w = Chip.width (Chip.text_width s) label in
          let x = r.pos.x +. ((r.w -. w) /. 2.)
          and y = r.pos.y +. ((r.h -. Chip.height) /. 2.) in
          Chip.draw s label on Rect.{ pos = Vec2d.{ x; y }; w; h = Chip.height }
      | Opponent _ | Map _ | Time _ | Watch -> ())
    buttons

(* [draw_menu s c buttons error] draws the game setup popup for [c]: its
   picture (the side [c] plays is picked in it), then the chips of
   [buttons] and [error], if any, under start *)
let draw_menu s c buttons error =
  let picture =
    if c.play_hunter then Display.Game_setup_camel else Display.Game_setup_cactus
  in
  (match Display.popup_picture s picture with
  | Some tex -> Raylib.draw_texture tex 0 0 Raylib.Color.white
  | None -> draw_fallback s buttons);
  List.iter
    (fun (b, label, on, r) ->
      match b with
      | Opponent _ | Map _ | Time _ | Watch -> Chip.draw s label on r
      | Side _ | Start -> ())
    buttons;
  (* Figma: start ends at y = 905 in the popup, which is 945 tall *)
  Option.iter
    (fun m ->
      let m = Display.fit_text s Display.Small m options_w in
      let w, h = Display.measure_text s Display.Small m in
      Display.draw_text s Display.Small m
        (fst popup +. 420. -. (w /. 2.))
        (snd popup +. 905. +. ((40. -. h) /. 2.))
        error_color)
    error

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

(* [draw_help_text ()] fades the game box and writes [help_lines] and
   [help_keys] over it: the help for when there is no help picture *)
let draw_help_text () =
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

let draw_help sprites =
  match Display.popup_picture sprites Display.Help with
  | Some tex -> Raylib.draw_texture tex 0 0 Raylib.Color.white
  | None -> draw_help_text ()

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
      let buttons = layout sprites opps c in
      Display.draw
        ~extra:(fun () ->
          if help then draw_help sprites else draw_menu sprites c buttons error)
        sprites (preview opps c) Game.Ongoing;
      let help_pressed = Raylib.is_key_pressed Raylib.Key.H in
      if help then loop ~help:(not help_pressed) c error
      else if help_pressed then loop ~help:true c error
      else
      let clicked = Ui.clicked (List.map (fun (b, _, _, r) -> (b, r)) buttons) in
      let start_pressed =
        Raylib.is_key_pressed Raylib.Key.Enter
        || Raylib.is_key_pressed Raylib.Key.Kp_enter
      in
      match clicked with
      | _ when start_pressed -> Some (Play (c, model_of opps c))
      | Some Start -> Some (Play (c, model_of opps c))
      | Some Watch -> Some (Showcase c)
      | Some (Side h) -> loop { c with play_hunter = h } error
      | Some (Map m) -> loop { c with map = m } error
      | Some (Time t) -> loop { c with time = t } error
      | Some (Opponent { model = Error m; file; _ }) ->
          let f = Option.value file ~default:"" in
          loop c (Some (Printf.sprintf "cannot load %s: %s" f m))
      | Some (Opponent o) -> loop { c with ai = o.file } None
      | None ->
          (* A and D pick a side, as the keys on the side tiles say *)
          if Raylib.is_key_pressed Raylib.Key.A then loop { c with play_hunter = false } error
          else if Raylib.is_key_pressed Raylib.Key.D then
            loop { c with play_hunter = true } error
          else if Raylib.is_key_pressed Raylib.Key.W then Some (Showcase c)
          else loop c error
    end
  in
  loop start error
