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

type door = { x : float; y : float; across_x : bool }

(* the four 40-wide side gaps of [World.default], each just wide enough for
   one block to seal: top and bottom in the middle wall (crossed along x),
   left and right beside the horizontal walls (crossed along y) *)
let default_doors =
  [
    { x = 200.; y = 40.; across_x = true };
    { x = 200.; y = 360.; across_x = true };
    { x = 40.; y = 200.; across_x = false };
    { x = 360.; y = 200.; across_x = false };
  ]

let near_gap ?(doors = default_doors) ?(min_gap = 100.) rng w =
  match (World.hiders w, World.hunters w, World.blocks w) with
  | [], _, _ | _, [], _ | _, _, [] -> w
  | (h : Entity.t) :: _, (u : Entity.t) :: _, blocks when doors <> [] ->
      let walls = World.walls w in
      let x0, y0, x1, y1 = bounds walls in
      let mid = Vec2d.{ x = (x0 +. x1) /. 2.; y = (y0 +. y1) /. 2. } in
      let rand lo hi = lo +. Random.State.float rng (hi -. lo) in
      let try_once () =
        let d = List.nth doors (Random.State.int rng (List.length doors)) in
        (* [a] across the door, [t] along it *)
        let at a t =
          if d.across_x then Vec2d.{ x = d.x +. a; y = d.y +. t } else Vec2d.{ x = d.x +. t; y = d.y +. a }
        in
        let across (p : Vec2d.t) = if d.across_x then p.x -. d.x else p.y -. d.y
        and along (p : Vec2d.t) = if d.across_x then p.y -. mid.y else p.x -. mid.x in
        let door_side = Float.compare (along Vec2d.{ x = d.x; y = d.y }) 0. in
        let s = if Random.State.bool rng then 1. else -1. in
        let half = World.block_size /. 2. in
        (* the block in the door or up to 45 short of it on the hider's side,
           and the hider behind it, touching its far side *)
        let off = rand 0. 45. in
        let bc = at (s *. off) (rand (-3.) 3.) in
        let block = Rect.{ pos = Vec2d.{ x = bc.x -. half; y = bc.y -. half }; w = 2. *. half; h = 2. *. half } in
        let hsize = h.size in
        let hc = at (s *. (off +. half +. rand 0. 3. +. (hsize /. 2.))) (rand (1. -. half -. (hsize /. 2.)) (half +. (hsize /. 2.) -. 1.)) in
        let entity (e : Entity.t) (c : Vec2d.t) =
          { e with pos = Vec2d.{ x = c.x -. (e.size /. 2.); y = c.y -. (e.size /. 2.) } }
        in
        let h' = entity h hc in
        (* the hunter on the other side of the door, in the same half of the
           map, so its short way to the hider is through the door *)
        let uc = Vec2d.{ x = rand x0 x1; y = rand y0 y1 } in
        let u' = entity u uc in
        (* move the block nearest the door there; the others stay *)
        let nearest =
          let dist (b : Rect.t) = Vec2d.dist (Rect.center b) bc in
          fst
            (List.fold_left
               (fun (bi, bd) (i, b) -> if dist b < bd then (i, dist b) else (bi, bd))
               (0, infinity)
               (List.mapi (fun i b -> (i, b)) blocks))
        in
        let blocks' = List.mapi (fun i b -> if i = nearest then block else b) blocks in
        let others = List.filteri (fun i _ -> i <> nearest) blocks' in
        let clear r = List.for_all (fun o -> not (Rect.overlaps o r)) in
        let hb = Entity.hitbox h' and ub = Entity.hitbox u' in
        let ok =
          clear block (walls @ others)
          && clear hb (walls @ blocks')
          && clear ub (walls @ blocks' @ [ hb ])
          && (s *. across uc) < -30.
          && door_side * Float.compare (along uc) 0. > 0
          && Float.abs (along uc) > 20.
          && Vec2d.dist hc uc >= min_gap
          && List.for_all
               (fun (e : Entity.t) ->
                 e.id = h.id || e.id = u.id || not (Rect.overlaps (Entity.hitbox e) hb || Rect.overlaps (Entity.hitbox e) ub))
               (World.entities w)
        in
        if not ok then None
        else
          let w = World.with_blocks w blocks' in
          let w =
            World.with_entities w
              (List.map
                 (fun (e : Entity.t) -> if e.id = h.id then h' else if e.id = u.id then u' else e)
                 (World.entities w))
          in
          Some (World.with_carrying w [ { hider = h.id; block = nearest } ])
      in
      let rec go n = if n = 0 then w else match try_once () with Some w -> w | None -> go (n - 1) in
      go max_tries
  | _ -> w
