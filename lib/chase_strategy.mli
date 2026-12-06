(** A hunter that finds its way around walls and blocks: it heads for the
    closest hider along a shortest path ([Pathfind.next_waypoint]) instead
    of straight at it, so it never gets stuck behind a wall. It always knows
    where every hider is, so it is a strong baseline to train and evaluate
    against, not a fair opponent for a person. A hider played by it runs
    like [Greedy_strategy]. It never grabs. *)

include Strategy.S
(** [decide w e] is [Strategy.move (direction w e)]. *)

val direction : World.t -> Entity.t -> Vec2d.t
(** [direction w e], for a hunter [e]: the unit vector from [e]'s center
    toward [Pathfind.next_waypoint] (on [Pathfind.for_entity w e]) to the
    center of the closest living hider (the first in [World.entities] order
    on a tie); [Vec2d.zero] if there is no living hider, no path to it, or
    [e] is already there. For a hider, [Greedy_strategy.direction w e]. *)
