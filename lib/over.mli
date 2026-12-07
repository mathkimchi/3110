(** The popup at the end of a round: whether you won, a line about how,
    the round's numbers in four chips, and play again, menu and quit
    buttons. *)

type round = {
  play_hunter : bool;  (** you played the camel (hunter); else the cactus *)
  opponent : string;  (** the opponent's name, as the STATS panel shows it *)
  classic : bool;  (** the map was [World.classic]; else [World.default] *)
  time_limit : float;  (** seconds the cactus had to survive *)
}
(** What the end popup says about a round, besides who won and when.
    RI: [time_limit > 0.]. *)

type button =
  | Play_again
  | Menu
  | Quit

val popup : round -> Game.outcome -> Display.popup option
(** [popup r o] is the popup for outcome [o] when you played the side [r]
    says: [Win_cactus] or [Lose_cactus] if you played the cactus,
    [Win_camel] or [Lose_camel] if you played the camel. [None] if [o] is
    [Ongoing]. *)

val subline : round -> Game.outcome -> time_left:float -> string
(** [subline r o ~time_left] is the sentence under the popup's headline
    for outcome [o], when [time_left] seconds of [r]'s time limit were
    left: how long the cactus had to survive if you won as the cactus, how
    long the catch took if you won as the camel, and how much time was left
    if you lost. Seconds taken are rounded down and seconds left are
    rounded up, so the two add up to a whole time limit. [""] if [o] is
    [Ongoing].
    Requires: [0. <= time_left <= r.time_limit]. *)

val time_survived : round -> time_left:float -> string
(** [time_survived r ~time_left] is the value of the "time survived" chip
    when [time_left] seconds of [r]'s time limit were left, e.g.
    ["13 s / 20 s"]: the seconds the cactus survived, rounded down, then
    the time limit.
    Requires: [0. <= time_left <= r.time_limit]. *)

val button_at : float -> float -> button option
(** [button_at x y] is the button at canvas pixel ([x], [y]) on any of the
    four end popups (they share one layout), or [None] if there is none
    there. Each button counts its left and top edges but not its right and
    bottom ones. *)

val draw : Display.sprites -> round -> Game.t -> Game.outcome -> unit
(** [draw s r g o] draws the end popup for outcome [o] of round [r], whose
    game is now [g]: the popup's picture from [s] (see
    [Display.popup_picture]), then the subline and the chips' values in the
    fonts of [s]. A value too wide for its chip is shortened to fit. If [s]
    has no picture for it, it writes who won, the subline and the keys
    instead. Draws nothing if [o] is [Ongoing].
    Requires: the Raylib window is open and drawing, inside
    [Display.draw]'s [extra]. *)

val clicked : unit -> button option
(** [clicked ()] is the end popup's button the mouse clicked this frame, or
    [None] if there was no click or it missed every button.
    Requires: the Raylib window is open. *)
