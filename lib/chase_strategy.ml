let center e = Rect.center (Entity.hitbox e)

(* strict < keeps the earlier hider on a tie *)
let closest_hider w me =
  List.fold_left
    (fun best (h : Entity.t) ->
      if not h.alive then best
      else
        let d = Vec2d.dist me (center h) in
        match best with Some (_, bd) when bd <= d -> best | _ -> Some (h, d))
    None (World.hiders w)

let direction w (e : Entity.t) =
  match e.role with
  | Entity.Hider -> Greedy_strategy.direction w e
  | Entity.Hunter -> (
      let me = center e in
      match closest_hider w me with
      | None -> Vec2d.zero
      | Some (h, _) -> (
          let g = Pathfind.for_entity w e in
          match Pathfind.next_waypoint g ~from:me ~to_:(center h) with
          | None -> Vec2d.zero
          | Some p -> Vec2d.normalize (Vec2d.sub p me)))

let decide w e = Strategy.move (direction w e)
