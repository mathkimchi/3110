(** Option chips: the pill-shaped choices of the game setup popup, drawn in
    code with the look of Figma's "Option chip" component, so that the game
    can list any choices and show which one is selected. *)

val height : float
(** [39.]: how tall a chip is, in canvas pixels. *)

val gap : float
(** [8.]: the space between two chips next to each other, and between two
    lines of chips. *)

val width : (string -> float) -> string -> float
(** [width text_w label] is how wide the chip for [label] is when
    [text_w label] is how wide its text is: the text and 18 on each side. *)

val flow :
  text_w:(string -> float) ->
  x:float ->
  y:float ->
  max_w:float ->
  string list ->
  Rect.t list
(** [flow ~text_w ~x ~y ~max_w labels] is where the chip of each label in
    [labels] goes, in the same order: left to right, [gap] apart, in lines
    that start at canvas pixel ([x], [y]) and are [height + gap] apart.
    Each chip is [width text_w label] wide and [height] tall. A chip that
    would end past [x + max_w] starts the next line instead, unless it is
    the first on its line.
    Requires: [text_w] is never negative. *)

val text_width : Display.sprites -> string -> float
(** [text_width s label] is how wide [label] is in a chip's text style,
    [Display.Small], with the fonts of [s]: the [text_w] to give [flow].
    Requires: the Raylib window is open. *)

val draw : Display.sprites -> string -> bool -> Rect.t -> unit
(** [draw s label selected r] draws a chip that fills [r] and says [label],
    centered, with the fonts of [s]. Selected: white, with a marigold
    border inside its edge and a soft shadow. Not selected: sand, with its
    text faded to 70%.
    Requires: the Raylib window is open and drawing, inside
    [Display.draw]'s [extra]. *)
