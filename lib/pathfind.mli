(** Paths around walls and blocks, on a grid of the positions an entity can
    stand at.

    The grid is in configuration space: a cell is free if an entity of the
    grid's [size] whose top-left corner is on that cell overlaps no
    obstacle, so the entity's size is already accounted for and any free
    cell is a place it can really be. Moving between two free cells next to
    each other is always possible, and a diagonal move is only allowed when
    both cells beside it are free, so a path never cuts a corner. Points
    passed in and returned are entity {e centers}. *)

type t
(** A grid for one entity size and one set of obstacles.
    AF: cell [(c, r)] stands for the entity with its top-left corner at
    [origin + (c * cell, r * cell)]; it is free iff that hitbox overlaps
    none of the obstacles.
    RI: [cols, rows >= 1]; the free array has [cols * rows] entries. *)

val default_cell : float
(** [10.], the cell side [build] uses unless told otherwise: every wall of
    [World.default] and [World.classic] lies on it. *)

val build : ?cell:float -> size:float -> Rect.t list -> t
(** [build ~cell ~size obstacles] is the grid with cells [cell] (default
    [default_cell]) apart for an entity of side [size] among [obstacles].
    It covers the bounding box of [obstacles] (for a map, its border walls):
    every cell keeps the whole entity inside that box.
    Raises [Invalid_argument] if [obstacles] is empty, [cell <= 0.], or the
    box is smaller than [size]. *)

val for_entity : ?cell:float -> World.t -> Entity.t -> t
(** [for_entity w e] is [build ~size:e.size] with the walls of [w] and every
    block of [w] except one [e] carries as obstacles: where [e] can go. *)

val obstacles : t -> Rect.t list
(** [obstacles g] is what [g] was built around. *)

val free : t -> Vec2d.t -> bool
(** [free g p] is whether an entity of [g]'s size centered on [p] overlaps
    none of [g]'s obstacles. *)

val clear : t -> Vec2d.t -> Vec2d.t -> bool
(** [clear g a b] is whether an entity of [g]'s size can slide in a straight
    line from center [a] to center [b] without running into an obstacle.
    Touching one (moving flush along a wall) is fine, and obstacles it
    already overlaps at [a] are ignored, as in [Physics.shift]. *)

val path : t -> from:Vec2d.t -> to_:Vec2d.t -> Vec2d.t list option
(** [path g ~from ~to_] is a shortest path on [g] (moves of [1] or [sqrt 2]
    cells) from the free cell nearest [from] to the free cell nearest
    [to_], as the centers of the cells it passes, both ends included.
    [None] if no path connects them or [g] has no free cell. *)

val distance : t -> from:Vec2d.t -> to_:Vec2d.t -> float option
(** [distance g ~from ~to_] is the length of [path g ~from ~to_] in world
    units, how far [from] is from [to_] going around obstacles; [None] if
    there is no path. *)

val next_waypoint : t -> from:Vec2d.t -> to_:Vec2d.t -> Vec2d.t option
(** [next_waypoint g ~from ~to_] is where an entity at [from] should head
    next to reach [to_]: [to_] itself if the way there is [clear], otherwise
    the furthest point along [path g ~from ~to_] that is [clear] from
    [from], so it heads straight across open ground instead of zigzagging
    from cell to cell. If no point is clear (e.g. [from] is wedged between
    cells), the second point of the path, or its only one. [None] if there
    is no path. *)

val route : t -> from:Vec2d.t -> to_:Vec2d.t -> (Vec2d.t * float) option
(** [route g ~from ~to_] is [next_waypoint g ~from ~to_] together with how
    far [to_] is: the straight distance if the way there is [clear],
    otherwise [distance g ~from ~to_]; found with one search. [None] if
    there is no path. *)
