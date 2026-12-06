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
let all = [ classic; rebalanced; current ]
let of_name n = List.find_opt (fun r -> r.name = n) all

let apply r w =
  World.with_entities w
    (List.map
       (fun (e : Entity.t) ->
         { e with speed = (match e.role with Hider -> r.hider_speed | Hunter -> r.hunter_speed) })
       (World.entities w))
