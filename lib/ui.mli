(** Clickable rectangles in popups, in canvas pixels. *)

val box : float * float -> float -> float -> float -> float -> Rect.t
(** [box (px, py) x y w h] is the [w] by [h] rectangle at ([x], [y]) inside
    a popup whose frame is at canvas pixel ([px], [py]): the numbers Figma
    shows for a layer in the popup, moved onto the canvas. *)

val inside : Rect.t -> float -> float -> bool
(** [inside r x y] is whether canvas pixel ([x], [y]) is in [r], counting
    its left and top edges but not its right and bottom ones, so two
    rectangles that touch never both have a pixel. *)

val find : ('a * Rect.t) list -> float -> float -> 'a option
(** [find buttons x y] is the first button in [buttons] whose rectangle has
    canvas pixel ([x], [y]), or [None] if none does. *)

val clicked : ('a * Rect.t) list -> 'a option
(** [clicked buttons] is the button in [buttons] the mouse clicked this
    frame, or [None] if there was no click or it missed every button.
    Requires: the Raylib window is open. *)
