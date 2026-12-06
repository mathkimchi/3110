(** The tunable rules of the game, which changed as the project went on, so
    a model can be replayed under the rules it was trained with. *)

type t = {
  name : string;  (** what [of_name] and [--rules] call it *)
  hider_speed : float;
  hunter_speed : float;
  carry_factor : float;  (** a hider carrying a block moves at this times its speed *)
  throttle : bool;
      (** [true]: a move shorter than 1 goes proportionally slower (see
          [Physics.displacement]); [false]: every move other than zero is at
          full speed, as before 2026-12-06 *)
}

val classic : t
(** ["classic"], the rules of the original game (to 2026-12-05) and of the
    first block runs: hider speed 120, hunter 90 (slower, so a careful hider
    can outrun it), carrying at [0.6] times speed, no throttle. *)

val rebalanced : t
(** ["rebalanced"] (2026-12-06): the hunter is slightly faster than the
    hider (126 vs 120), so the hider has to use walls and blocks; carrying
    at [0.85] times speed; no throttle. *)

val current : t
(** ["current"]: [rebalanced] with throttle, so agents can slow down or
    stand still. [Game] and [World] use these by default. *)

val boxes : t
(** ["boxes"] (2026-12-06): [current] with carrying at full speed ([1.]),
    so a hider loses nothing by holding a block as a shield. *)

val fair : t
(** ["fair"] (2026-12-06): [boxes] with the hunter at 122, only just
    faster than the hider (120), so a good hider can survive a short
    round. *)

val all : t list
(** [[classic; rebalanced; current; boxes; fair]], oldest first. *)

val of_name : string -> t option
(** [of_name n] is the rules in [all] named [n], if any. *)

val apply : t -> World.t -> World.t
(** [apply r w] is [w] with every hider's speed set to [r.hider_speed] and
    every hunter's to [r.hunter_speed]; nothing else changes. *)
