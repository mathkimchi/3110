(* Figma's "Option chip" (FINAL popup kit): 39 tall, a pill, Nunito SemiBold
   18 (the Small style) with 18 on each side; chips sit 8 apart *)
let height = 39.
let gap = 8.
let padding = 18.
let width text_w label = text_w label +. (2. *. padding)

let flow ~text_w ~x ~y ~max_w labels =
  (* [place cx cy labels] places [labels] with the next chip going at
     ([cx], [cy]) if it fits on that line *)
  let rec place cx cy = function
    | [] -> []
    | label :: rest ->
        let w = width text_w label in
        let cx, cy =
          if cx > x && cx +. w > x +. max_w then (x, cy +. height +. gap)
          else (cx, cy)
        in
        Rect.{ pos = Vec2d.{ x = cx; y = cy }; w; h = height }
        :: place (cx +. w +. gap) cy rest
  in
  place x y labels

let text_width s label = fst (Display.measure_text s Display.Small label)

(* the design system's colors *)
let ink = Raylib.Color.create 0 0 128 255
let faded_ink = Raylib.Color.create 0 0 128 179 (* ink at 70% *)
let sand = Raylib.Color.create 239 212 177 255 (* #EFD4B1 *)
let marigold = Raylib.Color.create 242 190 69 255 (* #F2BE45 *)

(* [rect r] is [r] as a Raylib rectangle *)
let rect (r : Rect.t) = Raylib.Rectangle.create r.pos.x r.pos.y r.w r.h

(* [pill r c] fills [r] with color [c], with its short sides fully round *)
let pill (r : Rect.t) c = Raylib.draw_rectangle_rounded (rect r) 1. 16 c

(* [grow r d] is [r] with [d] more on every side *)
let grow (r : Rect.t) d =
  Rect.{ pos = Vec2d.{ x = r.pos.x -. d; y = r.pos.y -. d }; w = r.w +. (2. *. d); h = r.h +. (2. *. d) }

(* [shadow r] is Figma's shadow/soft under [r]: #4A4A78 at 35%, 8 down,
   blurred 16. Raylib has no blur, so it stacks four faint pills that grow
   by 2 each; where they overlap they add up to about the same shade *)
let shadow (r : Rect.t) =
  let below = Rect.{ r with pos = Vec2d.{ r.pos with y = r.pos.y +. 8. } } in
  List.iter
    (fun d -> pill (grow below d) (Raylib.Color.create 74 74 120 24))
    [ 0.; 2.; 4.; 6. ]

let draw s label selected r =
  if selected then begin
    shadow r;
    (* a 3-wide border inside the edge: marigold, then white 3 in *)
    pill r marigold;
    pill (grow r (-3.)) Raylib.Color.white
  end
  else pill r sand;
  let w, h = Display.measure_text s Display.Small label in
  Display.draw_text s Display.Small label
    (r.pos.x +. ((r.w -. w) /. 2.))
    (r.pos.y +. ((r.h -. h) /. 2.))
    (if selected then ink else faded_ink)
