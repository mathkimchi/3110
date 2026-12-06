type action = { dir : Vec2d.t; grab : bool }

let move dir = { dir; grab = false }

module type S = sig
  val decide : World.t -> Entity.t -> action
end

module Stay : S = struct
  let decide _ _ = move Vec2d.zero
end
