let max_tries = 10_000

(* the smallest rectangle around every wall, as (min x, min y, max x, max y) *)
let bounds walls =
  List.fold_left
    (fun (x0, y0, x1, y1) (r : Rect.t) ->
      ( Float.min x0 r.pos.x,
        Float.min y0 r.pos.y,
        Float.max x1 (r.pos.x +. r.w),
        Float.max y1 (r.pos.y +. r.h) ))
    (infinity, infinity, neg_infinity, neg_infinity)
    walls

let center e = Rect.center (Entity.hitbox e)

(* [e] at a random spot that fits; [placed] are the entities already placed *)
let place rng ~min_gap obstacles (x0, y0, x1, y1) placed (e : Entity.t) =
  let fits (c : Entity.t) =
    let box = Entity.hitbox c in
    List.for_all (fun w -> not (Rect.overlaps w box)) obstacles
    && List.for_all
         (fun p ->
           (not (Rect.overlaps (Entity.hitbox p) box))
           && Vec2d.dist (center p) (center c) >= min_gap)
         placed
  in
  let rec try_ n =
    if n = 0 then failwith "Spawn.randomize: no room for an entity"
    else
      let x = x0 +. Random.State.float rng (Float.max 0. (x1 -. x0 -. e.size))
      and y = y0 +. Random.State.float rng (Float.max 0. (y1 -. y0 -. e.size)) in
      let c = { e with pos = Vec2d.{ x; y } } in
      if fits c then c else try_ (n - 1)
  in
  try_ max_tries

let randomize ?(min_gap = 100.) rng w =
  let walls = World.walls w in
  let box = bounds walls in
  let obstacles = walls @ World.blocks w in
  let placed =
    List.fold_left
      (fun placed e -> place rng ~min_gap obstacles box placed e :: placed)
      [] (World.entities w)
  in
  World.with_carrying (World.with_entities w (List.rev placed)) []

let near_block ?(hold = false) ?(min_gap = 100.) rng w =
  match (World.hiders w, World.blocks w) with
  | [], _ | _, [] -> w
  | (h : Entity.t) :: _, blocks ->
      let others = List.filter (fun (e : Entity.t) -> e.id <> h.id) (World.entities w) in
      let obstacles = World.walls w @ blocks in
      let s = h.size in
      let fits (c : Entity.t) =
        let box = Entity.hitbox c in
        List.for_all (fun o -> not (Rect.overlaps o box)) obstacles
        && List.for_all
             (fun (o : Entity.t) ->
               (not (Rect.overlaps (Entity.hitbox o) box)) && Vec2d.dist (center o) (center c) >= min_gap)
             others
      in
      let rec try_ n =
        if n = 0 then w
        else
          let i = Random.State.int rng (List.length blocks) in
          let (b : Rect.t) = List.nth blocks i in
          (* under [Game.reach] (4) from the block's side, overlapping it
             along that side by at least 1 *)
          let gap = Random.State.float rng 3. in
          let along lo len = lo -. s +. 1. +. Random.State.float rng (len +. s -. 2.) in
          let x, y =
            match Random.State.int rng 4 with
            | 0 -> (b.pos.x -. s -. gap, along b.pos.y b.h)
            | 1 -> (b.pos.x +. b.w +. gap, along b.pos.y b.h)
            | 2 -> (along b.pos.x b.w, b.pos.y -. s -. gap)
            | _ -> (along b.pos.x b.w, b.pos.y +. b.h +. gap)
          in
          let c = { h with pos = Vec2d.{ x; y } } in
          if not (fits c) then try_ (n - 1)
          else
            let w =
              World.with_entities w
                (List.map (fun (e : Entity.t) -> if e.id = h.id then c else e) (World.entities w))
            in
            if hold then World.with_carrying w [ { hider = h.id; block = i } ] else World.with_carrying w []
      in
      try_ max_tries
