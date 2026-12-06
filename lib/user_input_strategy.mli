(** The keyboard as a strategy: the entity it controls moves the way the human
    is pressing W/A/S/D or the arrow keys, and holds on to a block while
    Space is held. Reads live key state from Raylib, so a Raylib window must
    be open when [decide] is called. *)

include Strategy.S
(** [decide w e] ignores [w] and [e]: its direction is that of the W/A/S/D
    and arrow keys currently held down, and it grabs while Space is held. *)

val direction_of_keys : (Raylib.Key.t -> bool) -> Vec2d.t
(** [direction_of_keys down] is the sum of the directions of the W/A/S/D and
    arrow keys for which [down] is true: W/Up up, A/Left left, S/Down down,
    D/Right right (y grows downward). Opposite keys cancel out; no keys gives
    [Vec2d.zero]. *)

val grab_of_keys : (Raylib.Key.t -> bool) -> bool
(** [grab_of_keys down] is [down Space]. *)
