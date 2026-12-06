(** Game rules: grabbing blocks, moving everyone and deciding who gets
    caught. *)

type outcome = Hunters_win | Hiders_win | Ongoing
(** Who has won, by role; [Game] does not know which side the human is on.
    Hunters win by catching every hider; hiders win by surviving until the
    time limit. *)

type t
(** A game in progress: the world, the strategy controlling each entity, and
    how much game time has passed. *)

val carry_factor : float
(** [0.85], [Rules.current]'s: a hider carrying a block moves at this times
    its speed unless the game has other [rules]. *)

val reach : float
(** [4.]: how far a block's edge may be from a hider's hitbox for the hider
    to grab it. *)

val init :
  ?rules:Rules.t -> time_limit:float -> World.t -> (module Strategy.S) list -> t
(** [init ~rules ~time_limit w strats] is a game on [w] that the hiders win if any of
    them survives [time_limit] seconds, where the [i]th strategy in [strats]
    controls the [i]th entity of [World.entities w]. The game never reorders
    or removes entities, so this pairing holds for the whole game.
    Moves use the carry factor and throttle of [rules] (default
    [Rules.current]); speeds are the entities' own, so use [Rules.apply] on
    [w] for [rules]' speeds.
    Raises [Invalid_argument] if [time_limit <= 0.] or if [strats] and the
    entities differ in length. *)

val world : t -> World.t
(** [world g] is the current world of [g]. *)

val time_left : t -> float
(** [time_left g] is how many seconds the hiders still have to survive;
    never below [0.]. *)

val step : t -> float -> t * outcome
(** [step g dt] advances [g] by [dt] seconds:
    + every living entity's strategy decides an action from the same
      snapshot of the world;
    + in entity order, each living hider that wants to grab and carries
      nothing takes the free block within [reach] of it whose center is
      closest to its own (the first in [World.blocks] order on a tie), and
      each hider that does not want to grab drops what it carries, leaving
      the block where it is. Hunters never grab;
    + in entity order, each living entity moves for [dt] seconds against the
      world as earlier entities left it, at [carry_factor] times its speed
      if it carries a block. Its body is stopped by walls and by every block
      but its own; the block it carries moves with it and is also stopped by
      the other living entities (see [Physics.shift]);
    + each hider whose body overlaps the body of any living hunter dies (a
      carried block does not count) and drops what it carried.
    Dead entities do not move.

    The outcome is [Hunters_win] once no hider is alive. Otherwise, if the
    time had already run out before this step, nobody moves and the outcome
    is [Hiders_win]; so the step that uses up the time still plays out, and a
    catch during it is a hunter win. Otherwise the outcome is [Ongoing]. *)
