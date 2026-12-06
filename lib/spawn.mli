(** Random start positions, so each training round starts somewhere new. *)

val randomize : ?min_gap:float -> Random.State.t -> World.t -> World.t
(** [randomize ~min_gap rng w] is [w] with every entity moved to a random
    position drawn from [rng], keeping the entities' order and every field
    except [pos], keeping the walls and blocks where they are, and with
    nobody carrying anything. Each entity is placed uniformly at random so
    that its hitbox lies inside the bounding box of [w]'s walls, overlaps no
    wall, no block and no entity placed before it, and its center is at
    least [min_gap] (default [100.]) from the centers of the entities placed
    before it.
    Raises [Failure] if some entity still has no such position after 10000
    tries. Requires: [w] has at least one wall. *)

val near_block : ?hold:bool -> ?min_gap:float -> Random.State.t -> World.t -> World.t
(** [near_block ~hold ~min_gap rng w] is [w] with its first hider moved,
    using [rng], to a random spot beside a random block, close enough to
    grab it (less than 3 from one of its sides, overlapping that side by at
    least 1), overlapping no wall, block or other entity, and with its
    center at least [min_gap] (default [100.]) from every other entity's.
    The hider then carries that block if [hold] (default [false]), and
    nobody carries anything otherwise. [w] unchanged if it has no hider or
    no block, or if no such spot is found in 10000 tries. *)
