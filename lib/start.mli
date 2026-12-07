(** The start screen: the title popup the game opens on, with its start,
    help and quit buttons. *)

type button =
  | Play  (** "ENTER start" *)
  | Help  (** "H help" *)
  | Quit  (** "Q quit" *)

val button_at : float -> float -> button option
(** [button_at x y] is the button of the start popup at canvas pixel
    ([x], [y]), or [None] if there is no button there. A button covers its
    Figma rectangle, its left and top edges included, its right and bottom
    edges not. *)

val run : Display.sprites -> bool
(** [run s] shows the start popup over a game that does not move, until the
    player starts or quits. It is [true] if the player starts (Enter or the
    start button) and [false] if they quit (the quit button, Q, or closing
    the window). H or the help button shows the help popup instead, until
    H is pressed again.
    Requires: the Raylib window is open, and Q is its exit key. *)
