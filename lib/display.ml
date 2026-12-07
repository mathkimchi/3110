let string_of_outcome = function
  | Game.Hunters_win -> "Hunters_win"
  | Game.Hiders_win -> "Hiders_win"
  | Game.Ongoing -> "Ongoing"

let coords (e : Entity.t) = Printf.sprintf "(%.1f, %.1f)" e.pos.x e.pos.y

let string_of_role = function
  | Entity.Hider -> "Hider"
  | Entity.Hunter -> "Hunter"

let render g o =
  let w = Game.world g in
  let line (e : Entity.t) =
    let carry =
      match World.held_block w e.id with
      | Some i -> Printf.sprintf " carrying block %d" i
      | None -> ""
    in
    Printf.sprintf "%s %d: %s%s" (string_of_role e.role) e.id (coords e) carry
  in
  let time = Printf.sprintf "Time left: %.1f" (Game.time_left g) in
  let status = "Status: " ^ string_of_outcome o in
  String.concat "\n"
    (List.map line (World.entities w) @ [ time; status ])


let wall_color = Raylib.Color.create 192 136 88 255
(* [draw_rect color r] draws rectangle [r] filled with [color]. *)
let draw_rect color (r : Rect.t) =
  Raylib.draw_rectangle_rec (Raylib.Rectangle.create r.pos.x r.pos.y r.w r.h) color

let camel_color = Raylib.Color.create 192 48 48 255 (*red*)
let cactus_color = Raylib.Color.create 0 128 0 255 (*green*)


(* [color_of_role r] is the color that side [r] is drawn in. This is mostly placeholder until assets are imported/backup if assets don't load*)
let color_of_role = function
  | Entity.Hunter -> camel_color
  | Entity.Hider -> cactus_color

type text_style =
  | Title
  | Headline
  | Subhead
  | Number
  | Label
  | Key
  | Body
  | Small
  | Stat

let all_styles = [ Title; Headline; Subhead; Number; Label; Key; Body; Small; Stat ]

(* a text style as Figma gives it: its font file in assets/fonts (without
   .ttf), its size, its line height (times the size) and the space between
   letters, in canvas pixels *)
type style_spec = {
  file : string;
  size : float;
  line_height : float;
  spacing : float;
}

(* [spec st] is style [st] from the Type section of the Figma design system *)
let spec = function
  | Title -> { file = "Fredoka-Bold"; size = 60.; line_height = 1.05; spacing = 0. }
  | Headline -> { file = "Fredoka-SemiBold"; size = 42.; line_height = 1.1; spacing = 0. }
  | Subhead -> { file = "Fredoka-SemiBold"; size = 30.; line_height = 1.15; spacing = 0. }
  | Number -> { file = "Baloo2-ExtraBold"; size = 48.; line_height = 1.; spacing = 0. }
  (* Figma says letter spacing 4: that is 4% of the size, 0.84 pixels *)
  | Label -> { file = "Baloo2-Bold"; size = 21.; line_height = 1.2; spacing = 0.84 }
  | Key -> { file = "Baloo2-ExtraBold"; size = 24.; line_height = 1.; spacing = 0. }
  | Body -> { file = "Nunito-Bold"; size = 24.; line_height = 1.3; spacing = 0. }
  | Small -> { file = "Nunito-SemiBold"; size = 18.; line_height = 1.3; spacing = 0. }
  (* not in the design system: the values in the win and lose popups' stat
     chips. Figma's "auto" line height for Baloo 2 is 1.602 *)
  | Stat -> { file = "Baloo2-ExtraBold"; size = 22.; line_height = 1.602; spacing = 0. }

(* [raylib_scale file] is how many times bigger Raylib's font size is than
   Figma's for the same letters in [file]. Figma's size is the font's em;
   Raylib's spans the font's whole height, from its ascent to its descent
   (read from each file's hhea and head tables). *)
let raylib_scale = function
  | "Fredoka-Bold" | "Fredoka-SemiBold" -> 1.210
  | "Baloo2-Bold" | "Baloo2-ExtraBold" -> 1.602
  | _ -> 1.364 (* Nunito-Bold, Nunito-SemiBold *)

(* [raylib_size st] is the size to load and draw style [st] at in Raylib *)
let raylib_size st =
  let sp = spec st in
  Float.round (sp.size *. raylib_scale sp.file)

type popup =
  | Start
  | Help
  | Paused
  | Choose_side_cactus
  | Choose_side_camel
  | Game_setup_cactus
  | Game_setup_camel
  | Win_cactus
  | Win_camel
  | Lose_cactus
  | Lose_camel

let all_popups =
  [
    Start;
    Help;
    Paused;
    Choose_side_cactus;
    Choose_side_camel;
    Game_setup_cactus;
    Game_setup_camel;
    Win_cactus;
    Win_camel;
    Lose_cactus;
    Lose_camel;
  ]

(* [popup_file p] is the picture of popup [p] in assets/popups *)
let popup_file = function
  | Start -> "start"
  | Help -> "help"
  | Paused -> "paused"
  | Choose_side_cactus -> "choose_side_cactus"
  | Choose_side_camel -> "choose_side_camel"
  | Game_setup_cactus -> "game_setup_cactus"
  | Game_setup_camel -> "game_setup_camel"
  | Win_cactus -> "win_cactus"
  | Win_camel -> "win_camel"
  | Lose_cactus -> "lose_cactus"
  | Lose_camel -> "lose_camel"

type sprites = {
  camel : Raylib.Texture.t option;
  cactus : Raylib.Texture.t option;
  overlay : Raylib.Texture.t option;
  block : Raylib.Texture.t option;
  popups : (popup * Raylib.Texture.t) list;
  fonts : (text_style * Raylib.Font.t) list;
  wall : Raylib.Texture.t option;
}

(* [load_png path] is the picture in file [path], or [None] if there is no
   such file. *)
let load_png path =
  if Sys.file_exists path then begin
    let tex = Raylib.load_texture path in
    Raylib.set_texture_filter tex Raylib.TextureFilter.Bilinear;
    Some tex
  end
  else None

(* [load_font st] is style [st] paired with its font from assets/fonts,
   loaded at its Raylib size, or [None] if the font file does not exist. *)
let load_font st =
  let path = "assets/fonts/" ^ (spec st).file ^ ".ttf" in
  if Sys.file_exists path then begin
    let font = Raylib.load_font_ex path (int_of_float (raylib_size st)) None in
    Raylib.set_texture_filter (Raylib.Font.texture font) Raylib.TextureFilter.Bilinear;
    Some (st, font)
  end
  else None

(* [load_popup p] is popup [p] paired with its picture from assets/popups,
   or [None] if the picture file does not exist. *)
let load_popup p =
  match load_png ("assets/popups/" ^ popup_file p ^ ".png") with
  | Some tex -> Some (p, tex)
  | None -> None

let load_sprites () =
  {
    camel = load_png "assets/camel.png";
    cactus = load_png "assets/cactus.png";
    overlay = load_png "assets/overlay.png";
    block = load_png "assets/movable_wall.png";
    wall = load_png "assets/immovable_wall.png";
    popups = List.filter_map load_popup all_popups;
    fonts = List.filter_map load_font all_styles;
  }

let unload_sprites s =
  Option.iter Raylib.unload_texture s.camel;
  Option.iter Raylib.unload_texture s.cactus;
  Option.iter Raylib.unload_texture s.overlay;
  Option.iter Raylib.unload_texture s.block;
  List.iter (fun (_, tex) -> Raylib.unload_texture tex) s.popups;
  List.iter (fun (_, font) -> Raylib.unload_font font) s.fonts;
  Option.iter Raylib.unload_texture s.wall

let popup_picture s p = List.assoc_opt p s.popups

(* [sprite_of_role s r] is the picture for side [r], if [s] has one. *)
let sprite_of_role s = function
  | Entity.Hunter -> s.camel
  | Entity.Hider -> s.cactus

(* [draw_png tex r] draws the whole picture [tex] stretched to fill [r]. *)
let draw_png tex (r : Rect.t) =
  let w = float_of_int (Raylib.Texture.width tex) in
  let h = float_of_int (Raylib.Texture.height tex) in
  let whole_picture = Raylib.Rectangle.create 0. 0. w h in
  let target = Raylib.Rectangle.create r.pos.x r.pos.y r.w r.h in
  Raylib.draw_texture_pro tex whole_picture target (Raylib.Vector2.zero ()) 0.
    Raylib.Color.white
(* top-left corner of the see-through game box in overlay.png *)
let box_origin = Vec2d.{ x = 468.; y = 152. }

(* canvas pixels per world unit: the 400-wide world fills the 800-wide box *)
let world_scale = 2.

(* [on_screen r] is world rectangle [r] moved and stretched into the box. *)
let on_screen (r : Rect.t) : Rect.t =
  {
    pos = Vec2d.add box_origin (Vec2d.scale world_scale r.pos);
    w = world_scale *. r.w;
    h = world_scale *. r.h;
  }

(** [draw_wall s r] draws an immovable wall using repeated wall
    artwork, keeping the outer arena border unchanged. *)
let draw_wall s (r : Rect.t) =
  draw_rect wall_color (on_screen r);
  match s.wall with
  | None -> ()
  | Some tex ->
      if r.w < 400. && r.h < 400. then
        let horizontal = r.w >= r.h in
        let size = Float.min r.w r.h in
        let length = Float.max r.w r.h in
        let rec tiles offset =
          if offset < length then
            let amount = Float.min size (length -. offset) in
            let tile =
              if horizontal then
                Rect.{
                  pos = Vec2d.{ x = r.pos.x +. offset; y = r.pos.y };
                  w = amount;
                  h = size;
                }
              else
                Rect.{
                  pos = Vec2d.{ x = r.pos.x; y = r.pos.y +. offset };
                  w = size;
                  h = amount;
                }
            in
            draw_png tex (on_screen tile);
            tiles (offset +. amount)
        in
        if size > 0. then tiles 0.
(* [draw_entity s e] draws [e] as its picture from [s], or as a square in its
   side's color if [s] has no picture for it. *)
let draw_entity s (e : Entity.t) =
  match sprite_of_role s e.role with
  | Some tex -> draw_png tex (on_screen (Entity.hitbox e))
  | None -> draw_rect (color_of_role e.role) (on_screen (Entity.hitbox e))


let block_color = Raylib.Color.create 236 200 132 255 (* sand *)
let held_color = cactus_color

(* [draw_blocks s w] draws the blocks of [w] as the block picture from [s]
   or sand-colored squares; a carried block gets a green outline. *)
let draw_blocks s w =
  List.iteri
    (fun i b ->
      let r = on_screen b in
      (match s.block with
      | Some tex -> draw_png tex r
      | None -> draw_rect block_color r);
      if World.carrier w i <> None then
        Raylib.draw_rectangle_lines_ex
          (Raylib.Rectangle.create r.pos.x r.pos.y r.w r.h)
          4. held_color)
    (World.blocks w)

(* the size of overlay.png; everything is placed in these pixels *)
let canvas_w = 1324.
let canvas_h = 1080.

(* [fit_camera ()] shrinks or grows the whole canvas to fit the window,
   centered, without stretching it. *)
let fit_camera () =
  let win_w = float_of_int (Raylib.get_screen_width ()) in
  let win_h = float_of_int (Raylib.get_screen_height ()) in
  let zoom = Float.min (win_w /. canvas_w) (win_h /. canvas_h) in
  let offset =
    Raylib.Vector2.create
      ((win_w -. (canvas_w *. zoom)) /. 2.)
      ((win_h -. (canvas_h *. zoom)) /. 2.)
  in
  Raylib.Camera2D.create offset (Raylib.Vector2.zero ()) 0. zoom

let to_canvas v = Raylib.get_screen_to_world_2d v (fit_camera ())
let ink = Raylib.Color.create 0 0 128 255 (* navy, like the overlay text *)

let draw_text s st str x y color =
  let sp = spec st in
  let box_h = sp.size *. sp.line_height in
  match List.assoc_opt st s.fonts with
  | Some font ->
      (* Raylib puts the top of the font's full height at y; Figma centers
         that height in the line box, so move it down by half the difference *)
      let size = raylib_size st in
      let top = y +. ((box_h -. size) /. 2.) in
      Raylib.draw_text_ex font str (Raylib.Vector2.create x top) size sp.spacing color
  | None ->
      let top = y +. ((box_h -. sp.size) /. 2.) in
      Raylib.draw_text str (int_of_float x) (int_of_float top) (int_of_float sp.size) color

let measure_text s st str =
  let sp = spec st in
  let width =
    match List.assoc_opt st s.fonts with
    | Some font ->
        Raylib.Vector2.x (Raylib.measure_text_ex font str (raylib_size st) sp.spacing)
    | None -> float (Raylib.measure_text str (int_of_float sp.size))
  in
  (width, sp.size *. sp.line_height)

let fit_text s st str max_w =
  let fits t = fst (measure_text s st t) <= max_w in
  (* [shorten n] is the first [n] characters of [str] and "...", or the
     longest such text that fits *)
  let rec shorten n =
    let t = String.sub str 0 n ^ "..." in
    if n = 0 || fits t then t else shorten (n - 1)
  in
  if fits str then str else shorten (String.length str - 1)

(* [draw_stats s lines] writes [lines] down the STATS panel, one per row. *)
let draw_stats s lines =
  List.iteri
    (fun i line -> draw_text s Body line 64. (248. +. (34. *. float i)) ink)
    lines

let draw ?(extra = fun () -> ()) sprites g outcome =
  Raylib.begin_drawing ();
  Raylib.clear_background Raylib.Color.raywhite;
  Raylib.begin_mode_2d (fit_camera ());
  List.iter (draw_wall sprites) (World.walls (Game.world g));
  draw_blocks sprites (Game.world g);
  List.iter (draw_entity sprites) (World.entities (Game.world g));
  Option.iter (fun tex -> Raylib.draw_texture tex 0 0 Raylib.Color.white) sprites.overlay;
  let time_text = Printf.sprintf "Time: %.1f" (Game.time_left g) in
  let status_text = "Status: " ^ string_of_outcome outcome in
  draw_stats sprites [ time_text; status_text ];
  extra ();
  Raylib.end_mode_2d ();
  Raylib.end_drawing ()
