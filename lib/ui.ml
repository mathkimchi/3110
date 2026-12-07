let box (px, py) x y w h = Rect.{ pos = Vec2d.{ x = px +. x; y = py +. y }; w; h }

let inside (r : Rect.t) x y =
  x >= r.pos.x && x < r.pos.x +. r.w && y >= r.pos.y && y < r.pos.y +. r.h

let find buttons x y =
  List.find_map (fun (b, r) -> if inside r x y then Some b else None) buttons

let clicked buttons =
  if Raylib.is_mouse_button_pressed Raylib.MouseButton.Left then
    let p = Display.to_canvas (Raylib.get_mouse_position ()) in
    find buttons (Raylib.Vector2.x p) (Raylib.Vector2.y p)
  else None
