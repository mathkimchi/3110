type carry = { hider : int; block : int }

type t = {
  walls : Rect.t list;
  blocks : Rect.t list;
  carrying : carry list;
  entities : Entity.t list;
}

let init ~walls ~entities = { walls; blocks = []; carrying = []; entities }
let walls w = w.walls
let entities w = w.entities
let blocks w = w.blocks
let carrying w = w.carrying

let entities_by_role w role =
  List.filter (fun (e : Entity.t) -> e.role = role) w.entities

let hiders w = entities_by_role w Entity.Hider
let hunters w = entities_by_role w Entity.Hunter
let with_entities w entities = { w with entities }
let with_blocks w blocks = { w with blocks; carrying = [] }

let with_carrying w carrying =
  let n = List.length w.blocks in
  if List.exists (fun c -> c.block < 0 || c.block >= n) carrying then
    invalid_arg "World.with_carrying: no such block";
  { w with carrying }

let carry_of w id = List.find_opt (fun c -> c.hider = id) w.carrying
let held_block w id = Option.map (fun c -> c.block) (carry_of w id)
let carrier w i = Option.map (fun c -> c.hider) (List.find_opt (fun c -> c.block = i) w.carrying)

let rect x y w h = Rect.{ pos = Vec2d.{ x; y }; w; h }
let size = 400.
let thick = 20.

let border =
  [
    rect 0. 0. size thick; (* top *)
    rect 0. (size -. thick) size thick; (* bottom *)
    rect 0. 0. thick size; (* left *)
    rect (size -. thick) 0. thick size; (* right *)
  ]

(* the hunter is slightly faster, so a hider cannot just outrun it forever:
   it has to use walls and blocks *)
let speed = function Entity.Hider -> 120. | Entity.Hunter -> 126.

let entity id role x y : Entity.t =
  { id; role; pos = Vec2d.{ x; y }; size = 20.; speed = speed role; alive = true }

let players = [ entity 0 Entity.Hider 50. 50.; entity 1 Entity.Hunter 330. 330. ]

let classic =
  init ~walls:(border @ [ rect 190. 100. 20. 200. (* middle *) ]) ~entities:players

let block_size = 30.

(* a block of [block_size] centered on (x, y) *)
let block_at x y =
  let half = block_size /. 2. in
  rect (x -. half) (y -. half) block_size block_size

let default =
  let walls =
    border
    @ [
        (* the middle wall split in two, leaving the center open *)
        rect 190. 60. 20. 100.;
        rect 190. 240. 20. 100.;
        (* the new horizontal walls, one each side of the center *)
        rect 60. 190. 80. 20.;
        rect 260. 190. 80. 20.;
      ]
  in
  with_blocks (init ~walls ~entities:players)
    [ block_at 100. 100.; block_at 300. 100.; block_at 100. 300.; block_at 300. 300. ]
