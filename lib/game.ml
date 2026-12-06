(* game.ml *)

type outcome = Hunters_win | Hiders_win | Ongoing

let carry_factor = Rules.current.carry_factor
let reach = 4.

(* true if [e] overlaps any living hunter; only bodies count, never a
   carried block *)
let caught hunters (e : Entity.t) =
  List.exists
    (fun (h : Entity.t) ->
      h.alive && Rect.overlaps (Entity.hitbox h) (Entity.hitbox e))
    hunters

let any_alive es = List.exists (fun (e : Entity.t) -> e.alive) es

type t = {
  world : World.t;
  strategies : (module Strategy.S) list;
  time_limit : float;
  elapsed : float;  (** game seconds passed so far: the sum of every [dt] *)
  rules : Rules.t;  (** only its carry factor and throttle are used here *)
}

let init ?(rules = Rules.current) ~time_limit world strategies =
  if time_limit <= 0. then invalid_arg "Game.init: time_limit must be positive";
  if List.length strategies <> List.length (World.entities world) then
    invalid_arg "Game.init: need exactly one strategy per entity";
  { world; strategies; time_limit; elapsed = 0.; rules }

let world g = g.world
let time_left g = Float.max 0. (g.time_limit -. g.elapsed)

(* [r] grown by [d] on every side *)
let grow d (r : Rect.t) =
  Rect.{ pos = Vec2d.{ x = r.pos.x -. d; y = r.pos.y -. d }; w = r.w +. (2. *. d); h = r.h +. (2. *. d) }

let center r = Rect.center r

(* the index of the free block closest to [e] within [reach], if any *)
let block_in_reach w (e : Entity.t) =
  let me = Entity.hitbox e in
  let near = grow reach me in
  List.fold_left
    (fun (best, i) b ->
      let best =
        if World.carrier w i <> None || not (Rect.overlaps near b) then best
        else
          let d = Vec2d.dist (center me) (center b) in
          match best with Some (_, bd) when bd <= d -> best | _ -> Some (i, d)
      in
      (best, i + 1))
    (None, 0) (World.blocks w)
  |> fst |> Option.map fst

(* applies every living hider's grab or release, in entity order *)
let apply_grabs w decisions =
  List.fold_left
    (fun w ((e : Entity.t), (a : Strategy.action option)) ->
      match a with
      | Some a when e.alive && e.role = Entity.Hider -> (
          let held = World.held_block w e.id in
          match (a.grab, held) with
          | true, None -> (
              match block_in_reach w e with
              | None -> w
              | Some i ->
                  World.with_carrying w
                    ({ hider = e.id; block = i }
                    :: World.carrying w))
          | false, Some _ ->
              World.with_carrying w
                (List.filter (fun (c : World.carry) -> c.hider <> e.id) (World.carrying w))
          | _ -> w)
      | _ -> w)
    w decisions

(* the blocks of [w] with block [i] moved by [s] *)
let move_block w i s =
  List.mapi
    (fun j (b : Rect.t) -> if j = i then Rect.{ b with pos = Vec2d.add b.pos s } else b)
    (World.blocks w)

let keep_carrying w blocks =
  World.with_carrying (World.with_blocks w blocks) (World.carrying w)

(* moves entity number [k] of [w] as [a] says, against the world as it is
   now: its body runs into walls and every block but its own; a block it
   carries also runs into the other living entities *)
let move_one (rules : Rules.t) dt w k (a : Strategy.action option) =
  let e = List.nth (World.entities w) k in
  match a with
  | Some a when e.alive ->
      let held = World.held_block w e.id in
      let blocks = World.blocks w in
      let other_blocks = List.filteri (fun i _ -> Some i <> held) blocks in
      let body_obstacles = World.walls w @ other_blocks in
      let factor = if held = None then 1. else rules.carry_factor in
      let d = Physics.displacement e ~throttle:rules.throttle ~factor a.dir dt in
      let parts =
        (Entity.hitbox e, body_obstacles)
        ::
        (match held with
        | None -> []
        | Some i ->
            let others =
              List.filter_map
                (fun (o : Entity.t) ->
                  if o.id <> e.id && o.alive then Some (Entity.hitbox o) else None)
                (World.entities w)
            in
            [ (List.nth blocks i, body_obstacles @ others) ])
      in
      let s = Physics.shift parts d in
      let w =
        World.with_entities w
          (List.mapi
             (fun j (o : Entity.t) -> if j = k then { o with pos = Vec2d.add o.pos s } else o)
             (World.entities w))
      in
      (match held with None -> w | Some i -> keep_carrying w (move_block w i s))
  | _ -> w

let step g dt =
  let w = g.world in
  if not (any_alive (World.hiders w)) then (g, Hunters_win)
  (* time is checked before moving, so the step that uses it up still plays *)
  else if g.elapsed >= g.time_limit then (g, Hiders_win)
  else
    (* everyone decides from the same snapshot [w] *)
    let decisions =
      List.map2
        (fun (e : Entity.t) strat ->
          let module S = (val strat : Strategy.S) in
          if e.alive then Some (S.decide w e) else None)
        (World.entities w) g.strategies
    in
    let w = apply_grabs w (List.combine (World.entities w) decisions) in
    (* then everyone moves in turn, so nothing can move into something that
       has just moved *)
    let w = List.fold_left (fun w (k, a) -> move_one g.rules dt w k a) w (List.mapi (fun k a -> (k, a)) decisions) in
    (* check after everyone has moved, so a hunter walking into a hider counts *)
    let hunters = World.hunters w in
    let w =
      World.with_entities w
        (List.map
           (fun (e : Entity.t) ->
             if e.role = Hider && e.alive && caught hunters e then
               { e with alive = false }
             else e)
           (World.entities w))
    in
    (* a caught hider lets go of its block *)
    let alive id = List.exists (fun (e : Entity.t) -> e.id = id && e.alive) (World.entities w) in
    let w =
      World.with_carrying w
        (List.filter (fun (c : World.carry) -> alive c.hider) (World.carrying w))
    in
    let g = { g with world = w; elapsed = g.elapsed +. dt } in
    if any_alive (World.hiders w) then (g, Ongoing) else (g, Hunters_win)
