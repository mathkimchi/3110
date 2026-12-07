(** What the game window shows: [render] is the text, [draw] draws a frame. *)

val render : Game.t -> Game.outcome -> string
(** [render g o] lists each entity's role, id and coordinates (and
    "carrying block i" if it carries block [i]), then the
    seconds left in [g] (one decimal), then the outcome [o], one item per
    line. *)

type text_style =
  | Title  (** Figma "display": Fredoka Bold 60. Title screen only. *)
  | Headline  (** Fredoka SemiBold 42: popup ribbons, card names *)
  | Subhead  (** Fredoka SemiBold 30: panel and section titles *)
  | Number  (** Baloo 2 ExtraBold 48: big numbers *)
  | Label  (** Baloo 2 Bold 21, letters 4 px apart: HUD labels, tags *)
  | Key  (** Baloo 2 ExtraBold 24: keycap letters *)
  | Body  (** Nunito Bold 24: goals, reasons, normal text *)
  | Small  (** Nunito SemiBold 18: captions *)
  | Stat  (** Baloo 2 ExtraBold 22: values in the win and lose stat chips *)
(** The text styles of the Figma design system (its Type section), and
    [Stat], with their sizes in canvas pixels. *)

type popup =
  | Start  (** the title the game opens on *)
  | Help  (** how to play *)
  | Paused
  | Choose_side_cactus  (** choose your side, with the cactus picked *)
  | Choose_side_camel  (** choose your side, with the camel picked *)
  | Game_setup_cactus  (** set up your round, with the cactus picked *)
  | Game_setup_camel  (** set up your round, with the camel picked *)
  | Win_cactus  (** you won playing the cactus *)
  | Win_camel  (** you won playing the camel *)
  | Lose_cactus  (** you lost playing the cactus *)
  | Lose_camel  (** you lost playing the camel *)
(** The popups designed in Figma. Each one's picture is a file in
    [assets/popups], as big as the canvas: see-through, except the popup
    and the translucent dim behind it. *)

type sprites
(** The camel, cactus, block and overlay pictures, the popup pictures, and
    a font for each text style.
    AF: each picture is either loaded or missing; a side or block with no
    picture is drawn as a colored square. A style with no font is drawn in
    Raylib's built-in font at the same size.
    RI: every picture and font was loaded after the window opened, and
    each popup and each style has at most one picture or font. *)

val load_sprites : unit -> sprites
(** [load_sprites ()] loads [assets/camel.png], [assets/cactus.png],
    [assets/overlay.png], [assets/block.png], the picture of every popup
    from [assets/popups] and the font of every text style from
    [assets/fonts], skipping any file that does not exist.
    Requires: the Raylib window is open. *)

val unload_sprites : sprites -> unit
(** [unload_sprites s] frees the pictures in [s].
    Requires: the Raylib window is still open. *)

val popup_picture : sprites -> popup -> Raylib.Texture.t option
(** [popup_picture s p] is the picture of popup [p] in [s], or [None] if
    [s] has none. Draw it at canvas pixel (0, 0). *)

val draw : ?extra:(unit -> unit) -> sprites -> Game.t -> Game.outcome -> unit
(** [draw s g o] draws one frame showing [g]: the walls in brown, the blocks as
    the block picture (or sand squares, outlined in green while carried), the camel
    and cactus as their pictures from [s] (or red and green squares if a
    picture is missing), with the text of [render g o] on top. Then
    [extra ()] (default: does nothing) draws more in the same frame, in
    canvas pixels: the 1324 by 1080 pixels of [assets/overlay.png], scaled to
    fit the window.
    Requires: the Raylib window is open. *)

val draw_text :
  sprites -> text_style -> string -> float -> float -> Raylib.Color.t -> unit
(** [draw_text s st str x y c] writes [str] in style [st] and color [c] as
    Figma would in a text box whose top-left corner is canvas pixel
    ([x], [y]): one line, as tall as the style's line height, with the
    letters centered in it. So [x] and [y] can be copied from a text layer
    in Figma. Uses the font of [st] from [s], or Raylib's built-in font if
    [s] has none.
    Requires: the Raylib window is open and drawing, inside [Display.draw]'s
    [extra]. *)

val measure_text : sprites -> text_style -> string -> float * float
(** [measure_text s st str] is the width and height, in canvas pixels, of
    the text box [draw_text s st str] fills: the width of the letters and
    the line height of [st].
    Requires: the Raylib window is open. *)

val fit_text : sprites -> text_style -> string -> float -> string
(** [fit_text s st str w] is [str] if [measure_text s st str] is at most
    [w] wide; otherwise the longest beginning of [str] that, with "..."
    added, is at most [w] wide (just "..." if no beginning fits).
    Requires: the Raylib window is open. *)

val to_canvas : Raylib.Vector2.t -> Raylib.Vector2.t
(** [to_canvas p] is window point [p] (e.g. the mouse position) in the canvas
    pixels [draw] uses for [extra].
    Requires: the Raylib window is open. *)