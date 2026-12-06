(** Movement with collisions. Every entity's position changes only through
    this module, which [Game.step] uses once per living entity per step. *)

val shift : (Rect.t * Rect.t list) list -> Vec2d.t -> Vec2d.t
(** [shift parts d] is how far a shape made of several rectangles actually
    moves when it tries to move by [d]. Each part is a rectangle with the
    obstacles that rectangle may not run into (e.g. a hider with walls, and
    the block it carries with walls and other entities); all parts move
    together. The x part of [d] is applied first, then the y part. On each
    axis the move is cut short where any rectangle would first touch one of
    its obstacles, so the shape stops flush and still moves along the other
    axis: it slides along walls. The whole path is checked, so a fast move
    cannot skip through a thin wall. An obstacle a rectangle already
    overlaps is ignored, so nothing can get stuck. *)

val displacement :
  Entity.t -> ?throttle:bool -> ?factor:float -> Vec2d.t -> float -> Vec2d.t
(** [displacement e ~throttle ~factor dir dt] is the move [e] would make in
    direction [dir] in [dt] seconds at [factor] (default [1.]) times its
    speed, ignoring obstacles. If [throttle] (the default), that is also
    times [min 1. (length of dir)]: a [dir] of length 1 or more moves at full
    speed, a shorter one proportionally slower; otherwise every [dir] moves
    at full speed (the rule before 2026-12-06, see [Rules]). Is
    [Vec2d.zero] if [dir] is. *)

val move : Rect.t list -> Entity.t -> Vec2d.t -> float -> Entity.t
(** [move walls e dir dt] is [e] after moving [displacement e dir dt] with
    [walls] as its only obstacles: [shift] with the one
    part [(Entity.hitbox e, walls)]. Every field except [pos] is
    unchanged. *)
