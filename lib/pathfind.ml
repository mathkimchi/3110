type t = {
  origin : Vec2d.t;  (* top-left corner of the entity on cell (0, 0) *)
  cell : float;
  size : float;
  cols : int;
  rows : int;
  free : bool array;  (* cell (c, r) is index r * cols + c *)
  obstacles : Rect.t list;
}

let default_cell = 10.

let hitbox size (p : Vec2d.t) = Rect.{ pos = p; w = size; h = size }
let blocked obstacles box = List.exists (Rect.overlaps box) obstacles

let build ?(cell = default_cell) ~size obstacles =
  if obstacles = [] then invalid_arg "Pathfind.build: no obstacles";
  if cell <= 0. then invalid_arg "Pathfind.build: cell must be positive";
  let fold f init = List.fold_left (fun acc (r : Rect.t) -> f acc r) init obstacles in
  let x0 = fold (fun m r -> Float.min m r.pos.x) infinity
  and y0 = fold (fun m r -> Float.min m r.pos.y) infinity
  and x1 = fold (fun m r -> Float.max m (r.pos.x +. r.w)) neg_infinity
  and y1 = fold (fun m r -> Float.max m (r.pos.y +. r.h)) neg_infinity in
  if x1 -. x0 < size || y1 -. y0 < size then
    invalid_arg "Pathfind.build: obstacles span less than the entity";
  (* how many top-left corners, [cell] apart from the box's corner, keep the
     entity inside the box; the small slack absorbs rounding *)
  let count len = int_of_float (Float.floor (((len -. size) /. cell) +. 1e-9)) + 1 in
  let cols = count (x1 -. x0) and rows = count (y1 -. y0) in
  let origin = Vec2d.{ x = x0; y = y0 } in
  let free =
    Array.init (cols * rows) (fun i ->
        let c = i mod cols and r = i / cols in
        let p = Vec2d.{ x = x0 +. (float c *. cell); y = y0 +. (float r *. cell) } in
        not (blocked obstacles (hitbox size p)))
  in
  { origin; cell; size; cols; rows; free; obstacles }

(* [g] with [rects] added as obstacles, the same grid [build] would give for
   [g]'s obstacles and [rects] if [rects] lie inside [g]'s box. Only checks
   the cells near each rectangle. *)
let add g rects =
  let free = Array.copy g.free in
  let index lo hi n = (max 0 (int_of_float (Float.floor lo)), min (n - 1) (int_of_float (Float.ceil hi))) in
  List.iter
    (fun (r : Rect.t) ->
      (* cells whose box can reach into [r] *)
      let c0, c1 = index ((r.pos.x -. g.size -. g.origin.x) /. g.cell) ((r.pos.x +. r.w -. g.origin.x) /. g.cell) g.cols
      and r0, r1 = index ((r.pos.y -. g.size -. g.origin.y) /. g.cell) ((r.pos.y +. r.h -. g.origin.y) /. g.cell) g.rows in
      for row = r0 to r1 do
        for col = c0 to c1 do
          let i = (row * g.cols) + col in
          let p = Vec2d.{ x = g.origin.x +. (float col *. g.cell); y = g.origin.y +. (float row *. g.cell) } in
          if free.(i) && Rect.overlaps (hitbox g.size p) r then free.(i) <- false
        done
      done)
    rects;
  { g with free; obstacles = g.obstacles @ rects }

(* The walls never move, so the grid of the last walls asked for is kept
   and only the blocks are added to it each time; the training loop asks
   for a grid every step. Walls are compared physically: every world made
   from one map shares its wall list. *)
let wall_cache : (float * float * Rect.t list * t) option ref = ref None

let walls_grid cell size walls =
  match !wall_cache with
  | Some (c, s, ws, g) when c = cell && s = size && ws == walls -> g
  | _ ->
      let g = build ~cell ~size walls in
      wall_cache := Some (cell, size, walls, g);
      g

let for_entity ?(cell = default_cell) w (e : Entity.t) =
  let held = World.held_block w e.id in
  let blocks = List.filteri (fun i _ -> Some i <> held) (World.blocks w) in
  match World.walls w with
  | [] -> build ~cell ~size:e.size blocks
  | walls -> add (walls_grid cell e.size walls) blocks

let obstacles g = g.obstacles
let half g = g.size /. 2.
let top_left g (p : Vec2d.t) = Vec2d.{ x = p.x -. half g; y = p.y -. half g }
let free g p = not (blocked g.obstacles (hitbox g.size (top_left g p)))

(* the center of the entity on cell [i] *)
let center_of g i =
  let c = i mod g.cols and r = i / g.cols in
  Vec2d.
    {
      x = g.origin.x +. (float c *. g.cell) +. half g;
      y = g.origin.y +. (float r *. g.cell) +. half g;
    }

(* ---------- straight moves ---------- *)

(* Whether the segment from [a] to [b] passes through the inside of [r]
   (slab method): touching its edge or corner does not count. *)
let crosses_inside (r : Rect.t) (a : Vec2d.t) (b : Vec2d.t) =
  let axis lo hi p d =
    if d = 0. then if lo < p && p < hi then Some (neg_infinity, infinity) else None
    else
      let t1 = (lo -. p) /. d and t2 = (hi -. p) /. d in
      Some (Float.min t1 t2, Float.max t1 t2)
  in
  match
    ( axis r.pos.x (r.pos.x +. r.w) a.x (b.x -. a.x),
      axis r.pos.y (r.pos.y +. r.h) a.y (b.y -. a.y) )
  with
  | Some (ex, lx), Some (ey, ly) ->
      let enter = Float.max ex ey and leave = Float.min lx ly in
      enter < leave && enter < 1. && leave > 0.
  | _ -> false

(* The entity's hitbox sweeping from center [a] to [b] overlaps [r] exactly
   when its center's path crosses [r] grown by half the entity on each side
   (the Minkowski sum of the two squares). *)
let clear g a b =
  let h = half g in
  let start = hitbox g.size (top_left g a) in
  List.for_all
    (fun (r : Rect.t) ->
      Rect.overlaps start r
      ||
      let grown =
        Rect.{ pos = Vec2d.{ x = r.pos.x -. h; y = r.pos.y -. h }; w = r.w +. g.size; h = r.h +. g.size }
      in
      not (crosses_inside grown a b))
    g.obstacles

(* ---------- cells ---------- *)

let clamp lo hi n = max lo (min hi n)

(* The free cell nearest center [p]: one of the (up to) four cells around
   it if any is free, else the nearest free cell anywhere. *)
let snap g (p : Vec2d.t) =
  let q = top_left g p in
  let fx = (q.x -. g.origin.x) /. g.cell and fy = (q.y -. g.origin.y) /. g.cell in
  let cs = List.sort_uniq compare [ clamp 0 (g.cols - 1) (int_of_float (Float.floor fx)); clamp 0 (g.cols - 1) (int_of_float (Float.ceil fx)) ]
  and rs = List.sort_uniq compare [ clamp 0 (g.rows - 1) (int_of_float (Float.floor fy)); clamp 0 (g.rows - 1) (int_of_float (Float.ceil fy)) ] in
  let nearest candidates =
    List.fold_left
      (fun best i ->
        if not g.free.(i) then best
        else
          let d = Vec2d.dist p (center_of g i) in
          match best with Some (_, bd) when bd <= d -> best | _ -> Some (i, d))
      None candidates
  in
  let around = List.concat_map (fun r -> List.map (fun c -> (r * g.cols) + c) cs) rs in
  match nearest around with
  | Some (i, _) -> Some i
  | None -> Option.map fst (nearest (List.init (g.cols * g.rows) Fun.id))

(* the cells reachable in one move from [i], with what the move costs in
   cells: straight moves cost 1, diagonal ones sqrt 2 and need both cells
   beside them free *)
let neighbours g i =
  let c = i mod g.cols and r = i / g.cols in
  let ok c r = c >= 0 && c < g.cols && r >= 0 && r < g.rows && g.free.((r * g.cols) + c) in
  List.filter_map
    (fun (dc, dr) ->
      let c' = c + dc and r' = r + dr in
      if not (ok c' r') then None
      else if dc <> 0 && dr <> 0 && not (ok (c + dc) r && ok c (r + dr)) then None
      else Some ((r' * g.cols) + c', if dc <> 0 && dr <> 0 then sqrt 2. else 1.))
    [ (1, 0); (-1, 0); (0, 1); (0, -1); (1, 1); (1, -1); (-1, 1); (-1, -1) ]

module Queue = Set.Make (struct
  type t = float * int

  let compare = compare
end)

(* Dijkstra from cell [goal]: how many cells' worth of moves each cell is
   from it ([infinity] if unreachable). Stops once [stop] is settled. *)
let distances g ~goal ~stop =
  let dist = Array.make (g.cols * g.rows) infinity in
  dist.(goal) <- 0.;
  let rec loop q =
    match Queue.min_elt_opt q with
    | None -> ()
    | Some ((d, i) as top) ->
        let q = Queue.remove top q in
        if i = stop then ()
        else if d > dist.(i) then loop q
        else
          loop
            (List.fold_left
               (fun q (j, cost) ->
                 let d' = d +. cost in
                 if d' < dist.(j) then (
                   dist.(j) <- d';
                   Queue.add (d', j) q)
                 else q)
               q (neighbours g i))
  in
  loop (Queue.singleton (0., goal));
  dist

(* the cells of a shortest path from [start] to [goal], both included *)
let cell_path g ~start ~goal =
  let dist = distances g ~goal ~stop:start in
  if dist.(start) = infinity then None
  else
    (* walk downhill: some neighbour is always exactly one move closer *)
    let rec walk i acc =
      if i = goal then List.rev (i :: acc)
      else
        let next, _ =
          List.fold_left
            (fun (bi, bd) (j, cost) ->
              let d = dist.(j) +. cost in
              if d < bd then (j, d) else (bi, bd))
            (i, infinity) (neighbours g i)
        in
        walk next (i :: acc)
    in
    Some (walk start [])

let cells g ~from ~to_ =
  match (snap g from, snap g to_) with
  | Some start, Some goal -> cell_path g ~start ~goal
  | _ -> None

let path g ~from ~to_ = Option.map (List.map (center_of g)) (cells g ~from ~to_)

let rec length = function
  | a :: (b :: _ as rest) -> Vec2d.dist a b +. length rest
  | _ -> 0.

let distance g ~from ~to_ = Option.map length (path g ~from ~to_)

let route g ~from ~to_ =
  if clear g from to_ then Some (to_, Vec2d.dist from to_)
  else
    match path g ~from ~to_ with
    | None -> None
    | Some points -> (
        let d = length points in
        match List.find_opt (clear g from) (List.rev (points @ [ to_ ])) with
        | Some p -> Some (p, d)
        | None -> (
            match points with _ :: p :: _ | p :: _ -> Some (p, d) | [] -> None))

let next_waypoint g ~from ~to_ = Option.map fst (route g ~from ~to_)
