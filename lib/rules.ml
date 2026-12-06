type t = {
  name : string;
  hider_speed : float;
  hunter_speed : float;
  carry_factor : float;
  throttle : bool;
}

let classic =
  { name = "classic"; hider_speed = 120.; hunter_speed = 90.; carry_factor = 0.6; throttle = false }

let rebalanced =
  { name = "rebalanced"; hider_speed = 120.; hunter_speed = 126.; carry_factor = 0.85; throttle = false }

let current = { rebalanced with name = "current"; throttle = true }
(* 2026-12-06: no carry slowdown, so shielding costs the hider nothing *)
let boxes = { current with name = "boxes"; carry_factor = 1. }
(* 2026-12-06: the hunter only just faster than the hider *)
let fair = { boxes with name = "fair"; hunter_speed = 122. }
let all = [ classic; rebalanced; current; boxes; fair ]
let of_name n = List.find_opt (fun r -> r.name = n) all

let apply r w =
  World.with_entities w
    (List.map
       (fun (e : Entity.t) ->
         { e with speed = (match e.role with Hider -> r.hider_speed | Hunter -> r.hunter_speed) })
       (World.entities w))
