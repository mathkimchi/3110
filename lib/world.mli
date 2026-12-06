(** A snapshot of the game at one moment: the map, the movable blocks and
    everyone on it. Coordinates are screen-style: x grows rightward, y grows
    downward. *)

type carry = { hider : int; block : int }
(** Hider [hider] (an entity id) is carrying block number [block] (its index
    in [blocks]); the block moves exactly as the hider does. *)

type t
(** AF: [walls] never move; [blocks] are obstacles that hiders can carry;
    [carrying] says who carries which block; [entities] are everyone, in a
    fixed order.
    RI: every [carry.block] is an index into [blocks]; no block and no hider
    appears in two carries. *)

val init : walls:Rect.t list -> entities:Entity.t list -> t
(** [init ~walls ~entities] is the world containing exactly these, keeping the
    order of [entities], with no blocks. *)

val walls : t -> Rect.t list

val entities : t -> Entity.t list
(** [entities w] is every entity in [w], hiders and hunters alike, in order. *)

val entities_by_role : t -> Entity.role -> Entity.t list
(** [entities_by_role w r] is the entities in [w] whose role is [r], in order. *)

val hiders : t -> Entity.t list
(** [hiders w] is [entities_by_role w Hider]. *)

val hunters : t -> Entity.t list
(** [hunters w] is [entities_by_role w Hunter]. *)

val with_entities : t -> Entity.t list -> t
(** [with_entities w es] is [w] with its entities replaced by [es]. *)

val blocks : t -> Rect.t list
(** [blocks w] is the movable blocks of [w], in a fixed order: a block's
    index never changes. *)

val with_blocks : t -> Rect.t list -> t
(** [with_blocks w bs] is [w] with blocks [bs], none of them carried. *)

val carrying : t -> carry list
(** [carrying w] is who carries what in [w]. *)

val with_carrying : t -> carry list -> t
(** [with_carrying w cs] is [w] with carries [cs].
    Raises [Invalid_argument] if some [c.block] is not an index into
    [blocks w]. Requires: no block or hider appears in two carries. *)

val held_block : t -> int -> int option
(** [held_block w id] is the index of the block entity [id] carries, if
    any. *)

val carrier : t -> int -> int option
(** [carrier w i] is the id of the hider carrying block [i], if any. *)

val block_size : float
(** [30.], the side of every block on [default]. *)

val classic : t
(** The original map: a walled 400x400 arena with one wall in the middle and
    no blocks, the hider in the top-left and one hunter in the bottom-right.
    The hunter (speed 126) is slightly faster than the hider (speed 120). *)

val default : t
(** The block map: the same arena and players as [classic], but the middle
    wall is split in two (x 190-210, y 60-160 and 240-340), two walls run
    across (y 190-210, x 60-140 and 260-340), leaving the center open, and
    one block sits in the middle of each quadrant, centered on (100, 100),
    (300, 100), (100, 300) and (300, 300). Mirroring it left-right or
    top-bottom gives the same map. *)
