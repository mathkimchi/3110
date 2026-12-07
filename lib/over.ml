type round = {
  play_hunter : bool;
  opponent : string;
  classic : bool;
  time_limit : float;
}

type button =
  | Play_again
  | Menu
  | Quit

let ink = Raylib.Color.create 0 0 128 255 (* navy, like the overlay text *)

(* where the frame of every end popup is on the canvas, from Figma *)
let popup_at = (302., 199.)

(* Figma: the frame "buttons" is at (119.5, 505) in the popup, with play
   again, menu and quit at x = 0, 203 and 358 inside it *)
let buttons =
  [
    (Play_again, Ui.box popup_at (119.5 +. 0.) 505. 187. 56.);
    (Menu, Ui.box popup_at (119.5 +. 203.) 505. 139. 56.);
    (Quit, Ui.box popup_at (119.5 +. 358.) 505. 123. 56.);
  ]

let button_at x y = Ui.find buttons x y
let clicked () = Ui.clicked buttons

let popup r = function
  | Game.Ongoing -> None
  | Game.Hiders_win ->
      Some (if r.play_hunter then Display.Lose_camel else Display.Win_cactus)
  | Game.Hunters_win ->
      Some (if r.play_hunter then Display.Win_camel else Display.Lose_cactus)

(* [whole x] is [x] rounded down to a whole number, as text: "13" for
   13.9 *)
let whole x = string_of_int (int_of_float (Float.floor x))

(* [limit r] is [r]'s time limit as text: "20" for 20., "12.5" for 12.5 *)
let limit r = Printf.sprintf "%g" r.time_limit

let time_survived r ~time_left =
  Printf.sprintf "%s s / %s s" (whole (r.time_limit -. time_left)) (limit r)

let subline r o ~time_left =
  let taken = whole (r.time_limit -. time_left) in
  let left = whole (Float.ceil time_left) in
  match popup r o with
  | Some Display.Win_cactus ->
      Printf.sprintf "%ss on the clock, and the camel never touched you."
        (limit r)
  | Some Display.Win_camel ->
      Printf.sprintf "you caught the yummy cactus in %ss!" taken
  | Some Display.Lose_cactus ->
      Printf.sprintf "caught with %ss left. so close!" left
  | Some Display.Lose_camel -> Printf.sprintf "lost with %ss left. so close!" left
  | _ -> ""

(* [centered s st str cx y] writes [str] in style [st] with its text box
   centered on canvas column [cx] and its top at canvas row [y] *)
let centered s st str cx y =
  let w, _ = Display.measure_text s st str in
  Display.draw_text s st str (cx -. (w /. 2.)) y ink

(* [chips s r g won] writes the values of the four stat chips, shortened
   to fit. Figma: the round summary is at (80, 377) in the popup; each chip
   has an x and a width in it, and its value starts some way into the chip.
   The time and opponent chips sit 2.5 closer together in the lose popups.
   Figma's chips grow with their value, but these are part of the picture,
   so a value may run to 6 before its chip's round end *)
let chips s r g won =
  let px, py = popup_at in
  (* [room chip_w value_x] is how wide a value starting [value_x] into a
     chip [chip_w] wide may be *)
  let room chip_w value_x = chip_w -. value_x -. 6. in
  (* [value str chip_x chip_w value_x y] writes [str] in the chip at
     [chip_x] in the round summary, [chip_w] wide, starting [value_x] into
     the chip, with its top [y] below the summary's top *)
  let value str chip_x chip_w value_x y =
    let str = Display.fit_text s Display.Stat str (room chip_w value_x) in
    Display.draw_text s Display.Stat str (px +. 80. +. chip_x +. value_x)
      (py +. 377. +. y) ink
  in
  let nudge = if won then 0. else 2.5 in
  let time_w = 248. -. (2. *. nudge) in
  let time = time_survived r ~time_left:(Game.time_left g) in
  (* "100 s / 100 s" is too wide for its chip; "100s/100s" is not *)
  let time =
    if fst (Display.measure_text s Display.Stat time) <= room time_w 135. then time
    else String.concat "" (String.split_on_char ' ' time)
  in
  value time (16. +. nudge) time_w 135. 6.;
  value r.opponent (274. -. nudge) 270. 103. 6.;
  value (if r.classic then "classic" else "blocks") 111. 144. 60. 63.;
  value (if r.play_hunter then "hunter" else "hider") 265. 184. 114. 63.

let draw s r g o =
  match popup r o with
  | None -> ()
  | Some p -> (
      let won = p = Display.Win_cactus || p = Display.Win_camel in
      let sub = subline r o ~time_left:(Game.time_left g) in
      (* Figma: the subline's text box is (40, 322) in the popup, 640 wide *)
      let cx = fst popup_at +. 40. +. 320. and sub_y = snd popup_at +. 322. in
      match Display.popup_picture s p with
      | Some tex ->
          Raylib.draw_texture tex 0 0 Raylib.Color.white;
          centered s Display.Body sub cx sub_y;
          chips s r g won
      | None ->
          (* the popups' dim: #4A4A78 at 55% *)
          Raylib.draw_rectangle 12 12 1300 1056 (Raylib.Color.create 74 74 120 140);
          centered s Display.Title (if won then "you win!" else "you lost") cx
            (sub_y -. 80.);
          centered s Display.Body sub cx sub_y;
          centered s Display.Body "R play again, M menu, Q quit" cx (sub_y +. 60.))
