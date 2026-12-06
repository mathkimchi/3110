(* how far rect [r] can go along x by [dx] before hitting [o]: [dx] itself if
   [o] is not in the way. [o] is in the way if the area [r] sweeps through
   overlaps it, so a fast move cannot skip over a thin wall. *)
let limit_x (r : Rect.t) dx (o : Rect.t) =
  let swept = Rect.{ r with pos = { r.pos with x = Float.min r.pos.x (r.pos.x +. dx) }; w = r.w +. Float.abs dx } in
  if dx = 0. || Rect.overlaps r o || not (Rect.overlaps swept o) then dx
  else if dx > 0. then o.pos.x -. (r.pos.x +. r.w)
  else o.pos.x +. o.w -. r.pos.x

let limit_y (r : Rect.t) dy (o : Rect.t) =
  let swept = Rect.{ r with pos = { r.pos with y = Float.min r.pos.y (r.pos.y +. dy) }; h = r.h +. Float.abs dy } in
  if dy = 0. || Rect.overlaps r o || not (Rect.overlaps swept o) then dy
  else if dy > 0. then o.pos.y -. (r.pos.y +. r.h)
  else o.pos.y +. o.h -. r.pos.y

(* the part of [d] that every part can travel, along one axis *)
let limit limit_axis parts d =
  List.fold_left
    (fun d (r, obstacles) ->
      List.fold_left
        (fun d o ->
          let l = limit_axis r d o in
          if Float.abs l < Float.abs d then l else d)
        d obstacles)
    d parts

let moved (dx, dy) (r : Rect.t) = Rect.{ r with pos = Vec2d.add r.pos { x = dx; y = dy } }

let shift parts (d : Vec2d.t) =
  let dx = limit limit_x parts d.x in
  let parts = List.map (fun (r, obs) -> (moved (dx, 0.) r, obs)) parts in
  let dy = limit limit_y parts d.y in
  Vec2d.{ x = dx; y = dy }

(* a [dir] shorter than 1 moves that fraction of full speed, so a policy
   can slow down or stand still; longer ones move at full speed *)
let displacement (e : Entity.t) ?(throttle = true) ?(factor = 1.) dir dt =
  let throttle = if throttle then Float.min 1. (Vec2d.len dir) else 1. in
  Vec2d.scale (e.speed *. factor *. dt *. throttle) (Vec2d.normalize dir)

let move walls (e : Entity.t) dir dt =
  let s = shift [ (Entity.hitbox e, walls) ] (displacement e dir dt) in
  { e with pos = Vec2d.add e.pos s }
