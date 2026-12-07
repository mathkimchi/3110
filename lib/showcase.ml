(* How the game and its AI evolved: plays one saved model after another, in
   the order they were made, each on its map and under the rules it was
   trained with, with a caption saying what changed. Each stage plays
   [rounds_per_stage] rounds and moves on, unless A turned that off.

   Keys: Right or N next stage, Left or P previous (or click a numbered
   stage button along the bottom), R new round, A auto-advance on/off,
   > and < or 1-4 speed 1x/5x/20x/max (or click a speed button), M back
   to the menu, Q quit. *)

type stage = {
  title : string;
  date : string;
  notes : string list;  (** the caption, one paragraph per entry *)
  file : string;  (** the model; a side it has no network for is greedy *)
  classic_map : bool;
  rules : Rules.t;
  explore : bool;
      (** sample moves (and grabs) with the noise the model trained with,
          instead of its best moves *)
}

let stage ?(explore = false) ?(classic_map = false) title date rules file notes =
  { title; date; notes; file; classic_map; rules; explore }

(* the classic map, learned again from scratch with checkpoints by
   [train --map=classic --rules=classic --checkpoint-every=250
   --out=models/history/classic.txt] (see the README) *)
let classic_step n notes =
  stage ~classic_map:true
    (Printf.sprintf "Classic map: %d training rounds" n)
    "Nov 27" Rules.classic
    (if n = 2000 then "models/history/classic.txt"
     else Printf.sprintf "models/history/classic.round%d.txt" n)
    notes

let stages =
  [
    classic_step 0
      [
        "The original game: one wall, one hider (cactus) and one hunter (camel).";
        "Both sides are fresh neural networks that have not trained at all: \
         each drifts one way until it hits a wall. The hider survives 92% of \
         rounds.";
        "Hunter speed 90, hider 120: a careful hider can always outrun the hunter.";
      ];
    classic_step 250
      [
        "After 250 rounds of PPO self-play the hunter goes for the hider: catches \
         jump, and the hider survives only 57% of rounds.";
        "But it jiggles, reversing on 9 of every 10 steps and barely moving.";
      ];
    classic_step 2000
      [
        "2000 rounds: the hunter moves steadily (reversing on 1 step in 10) at ten \
         times its earlier speed, but the faster hider survives 78%.";
      ];
    stage "Blocks: hider learns the new map" "Dec 6" Rules.classic
      "models/history/blocks-phase1-upgraded.txt"
      [
        "The block map: split walls and four blocks the hider can grab and carry \
         with Space.";
        "The classic hider was upgraded to see the closest block, then trained \
         1000 rounds against the greedy hunter, which runs straight at it.";
      ];
    stage "Blocks: both sides learn" "Dec 6" Rules.classic "models/history/blocks-phase2-ppo-vs-ppo.txt"
      [
        "Both sides trained against each other for 2000 rounds.";
        "With the hunter still slower, the hider won 95% of rounds just by running: \
         nothing pushed it to use the blocks.";
      ];
    stage "Rebalanced: a faster hunter" "Dec 6" Rules.rebalanced
      "models/blocks-rebalance-ppo-vs-ppo.txt"
      [
        "The hunter is now slightly faster than the hider (126 vs 120), and carrying \
         a block slows the hider less (0.85x instead of 0.6x).";
        "After 2000 more rounds the hunter caught up: running alone no longer works.";
      ];
    stage "Rewarding shields" "Dec 6" Rules.rebalanced "models/history/blocks-shield.round500.txt"
      [
        "We rewired the hider to keep holding blocks, then paid it extra for \
         every step a block is between it and the hunter.";
        "It still prefers running to hiding behind blocks.";
      ];
    stage "Speed control" "Dec 6" Rules.current "models/blocks-throttle.txt"
      [
        "Moves used to be full speed in any direction, so an unsure hunter jiggled \
         back and forth. Now a small move is a slow one.";
        "Retrained 2000 rounds under the new rule.";
        "But the hunter only sees where the hider is, not the walls: it runs \
         straight at the hider and gets stuck pushing into walls.";
      ];
    stage ~explore:true "Seeing walls: ray sensors" "Dec 6" Rules.current
      "models/history/blocks-rays.txt"
      [
        "Each side now casts 8 rays to feel how far the nearest wall or block \
         is in each direction, then trained 2000 rounds.";
        "The hunter catches more, but wedges itself into corners.";
        "Shown with exploration noise, as in training.";
      ];
    stage ~explore:true "Rewarding the shortest path" "Dec 6" Rules.current
      "models/history/blocks-path-shaping.txt"
      [
        "A grid search finds the shortest way around walls and blocks; the \
         hunter earns reward each step it gets closer along that path.";
        "From its rays alone it still cannot find the way out of a corner.";
        "Shown with exploration noise, as in training.";
      ];
    stage ~explore:true "Following the path" "Dec 6" Rules.current "models/blocks-waypoint.txt"
      [
        "Both sides now also see which way the shortest path to the other \
         starts. After 2000 rounds the hunter follows it around walls and never \
         gets stuck: the hider survived 0 of 100 rounds.";
        "Shown with exploration noise, as in training.";
      ];
    stage "Smoother moves" "Dec 6" Rules.fair "models/blocks-smooth.txt"
      [
        "Each side now decides 4 times a second instead of 20 and keeps going \
         in between, and while training its random tries drift instead of \
         being drawn fresh every step.";
        "After 4000 more rounds neither side jiggles, and the hunter no \
         longer hovers next to the hider: it slows down near it on 0.1% of \
         steps, down from 76%.";
        "Shown with the hunter only just faster than the hider (122 vs 120) \
         and carrying at full speed: the hider survives 36% of 30 s rounds.";
      ];
    stage "Hider trains against a frozen hunter" "Dec 6" Rules.fair
      "models/history/hider-detour3.txt"
      [
        "The hunter stopped learning so the hider had a fixed opponent; \
         carrying no longer slowed it, rounds often started beside a block, \
         and it was paid for detours its blocks forced on the hunter.";
        "After 3000 rounds it survives 49% of 30 s rounds, but by running: \
         it learned to let go of blocks, not to use them.";
      ];
    (* skipped until the final run saves its model there; update the
       caption with that run's eval numbers *)
    stage "Sealing doorways with boxes" "Dec 7" Rules.fair "models/history/hider-gap.txt"
      [
        "Each of the four narrow side gaps is just wide enough for one box to \
         seal, forcing the hunter all the way around through the middle.";
        "So half the rounds started with the hider carrying a box at a gap, \
         and it was paid a little for every step it held a box and a lot for \
         every step a box blocked the hunter's shortest path.";
        "Instead of dropping boxes, it now carries one about a third of the \
         time.";
      ];
  ]

(* ---------- drawing ---------- *)

let ink = Raylib.Color.create 0 0 128 255
let hunter_color = Raylib.Color.create 192 48 48 255
let hider_color = Raylib.Color.create 0 128 0 255
let text ?(size = 20) s x y c = Raylib.draw_text s x y size c

(* [wrap size width s] is [s] split into lines no wider than [width] pixels *)
let wrap size width s =
  let words = String.split_on_char ' ' s |> List.filter (( <> ) "") in
  let lines, cur =
    List.fold_left
      (fun (lines, cur) w ->
        let tried = if cur = "" then w else cur ^ " " ^ w in
        if cur <> "" && Raylib.measure_text tried size > width then (cur :: lines, w)
        else (lines, tried))
      ([], "") words
  in
  List.rev (if cur = "" then lines else cur :: lines)

(* [button r label ~on] draws a rounded button over canvas rectangle [r],
   filled in navy if [on] *)
let button r label ~on =
  Raylib.draw_rectangle_rounded r 0.5 8 (if on then ink else Raylib.Color.white);
  let w = float (Raylib.measure_text label 20) in
  text label
    (int_of_float (Raylib.Rectangle.x r +. ((Raylib.Rectangle.width r -. w) /. 2.)))
    (int_of_float (Raylib.Rectangle.y r +. ((Raylib.Rectangle.height r -. 20.) /. 2.)))
    (if on then Raylib.Color.white else ink)

(* [clicked buttons] is the value of the button in [buttons] clicked since
   the last frame, if any *)
let clicked buttons =
  if Raylib.is_mouse_button_pressed Raylib.MouseButton.Left then
    let p = Display.to_canvas (Raylib.get_mouse_position ()) in
    List.find_map
      (fun (x, r) -> if Raylib.check_collision_point_rec p r then Some x else None)
      buttons
  else None

(* [hovered buttons] is the value of the button the mouse is over, if any *)
let hovered buttons =
  let p = Display.to_canvas (Raylib.get_mouse_position ()) in
  List.find_map
    (fun (x, r) -> if Raylib.check_collision_point_rec p r then Some x else None)
    buttons

(* the speed buttons, in the free part of the top bar as in training *)
let speed_buttons =
  List.mapi
    (fun i s -> (s, Raylib.Rectangle.create (1000. +. (68. *. float i)) 50. 60. 42.))
    Trainer.speeds

let speed_label s = if s = infinity then "max" else Printf.sprintf "%gx" s

(* one numbered button per stage, along the bottom below the game box *)
let stage_buttons n =
  let gap = 4. and left = 456. and width = 628. in
  let w = Float.min 56. ((width -. (gap *. float (n - 1))) /. float n) in
  List.init n (fun i ->
      (i, Raylib.Rectangle.create (left +. (float i *. (w +. gap))) 988. w 50.))

(* rounds a stage plays before moving on by itself *)
let rounds_per_stage = 3

(* the caption in the STATS panel, below the time and status lines; ends
   above the dunes at the bottom of the panel *)
let draw_caption ~index ~count st ~hider_wins ~hunter_wins ~auto =
  let x = 64 and width = 345 in
  let y = ref 330 in
  let line ?(size = 20) ?(c = ink) s =
    text ~size s x !y c;
    y := !y + size + 6
  in
  line ~size:18 (Printf.sprintf "Stage %d of %d  -  %s" (index + 1) count st.date);
  List.iter (fun l -> line ~size:24 l) (wrap 24 width st.title);
  y := !y + 6;
  List.iter
    (fun p ->
      List.iter (fun l -> line ~size:18 l) (wrap 18 width p);
      y := !y + 4)
    st.notes;
  y := !y + 4;
  line ~size:18
    (Printf.sprintf "Rules: %s (hunter %g, hider %g)" st.rules.name st.rules.hunter_speed
       st.rules.hider_speed);
  text ~size:20 (Printf.sprintf "hunter %d" hunter_wins) x !y hunter_color;
  text ~size:20 (Printf.sprintf "hider %d" hider_wins) (x + 130) !y hider_color;
  y := !y + 30;
  line ~size:16
    (if auto then
       Printf.sprintf "Next stage after %d rounds (A: stay)" rounds_per_stage
     else "Staying on this stage (A: auto-advance)");
  line ~size:16 "N/P or click: stage   R: new round";
  line ~size:16 "1-4 or </>: speed   M: menu   Q: quit"

(* the stage buttons, and the title of the one under the mouse above them *)
let draw_stage_buttons stages index =
  let buttons = stage_buttons (Array.length stages) in
  List.iter (fun (i, r) -> button r (string_of_int (i + 1)) ~on:(i = index)) buttons;
  match hovered buttons with
  | Some i ->
      let st, _ = stages.(i) in
      let label = Printf.sprintf "%d. %s" (i + 1) st.title in
      let w = Raylib.measure_text label 20 in
      Raylib.draw_rectangle 456 956 (w + 16) 28 Raylib.Color.white;
      text label 464 960 ink
  | None -> ()

(* ---------- playing ---------- *)

(* [player rng ~explore ~repeat ag] plays [ag]'s best moves, or samples
   them with its exploration noise if [explore], deciding every [repeat]
   steps as it trained to *)
let player rng ~explore ~repeat ag =
  Trainer.repeat ~every:repeat
    (if explore then Trainer.noisy_player rng ag else Trainer.best_player ag)

let time_limit = 30.

(* a new round of [st] from random start positions *)
let new_round rng st (model : Weights.t) =
  let map = if st.classic_map then World.classic else World.default in
  let w = Spawn.randomize rng (Rules.apply st.rules map) in
  let side pick : (module Strategy.S) =
    match pick model with
    | Some ag -> player rng ~explore:st.explore ~repeat:model.repeat ag
    | None -> (module Greedy_strategy)
  in
  let hider = side (fun (m : Weights.t) -> m.hider)
  and hunter = side (fun (m : Weights.t) -> m.hunter) in
  let strategies =
    List.map
      (fun (e : Entity.t) -> match e.role with Hider -> hider | Hunter -> hunter)
      (World.entities w)
  in
  Game.init ~rules:st.rules ~time_limit w strategies

(* the stages whose models exist and load, each with its model; a missing
   or broken one is skipped with a note *)
let available () =
  List.filter_map
    (fun st ->
      if not (Sys.file_exists st.file) then (
        Printf.printf "skipping \"%s\": %s not found\n%!" st.title st.file;
        None)
      else
        match Weights.load st.file with
        | w -> Some (st, w)
        | exception (Sys_error m | Failure m) ->
            Printf.printf "skipping \"%s\": %s\n%!" st.title m;
            None)
    stages
  |> Array.of_list

let run sprites =
  let stages = available () in
  let count = Array.length stages in
  if count = 0 then (
    prerr_endline "showcase: no models found";
    true)
  else
  let rng = Random.State.make [| 3110 |] in
  let index = ref 0 and speed = ref 1. and auto = ref true in
  let hider_wins = ref 0 and hunter_wins = ref 0 in
  let start () =
    let st, model = stages.(!index) in
    (new_round rng st model, Game.Ongoing)
  in
  let game = ref (start ()) in
  let go_to i =
    index := (i + count) mod count;
    hider_wins := 0;
    hunter_wins := 0;
    game := start ()
  in
  (* game seconds not yet stepped, so every step is [Trainer.dt] as in
     training; and the wall-clock time a finished round has been shown *)
  let pending = ref 0. and shown_over = ref 0. in
  let finish o =
    pending := 0.;
    shown_over := 0.;
    match o with
    | Game.Hiders_win -> incr hider_wins
    | Game.Hunters_win -> incr hunter_wins
    | Game.Ongoing -> ()
  in
  let back = ref false in
  while not (!back || Raylib.window_should_close ()) do
    let frame = Raylib.get_frame_time () in
    (match !game with
    | g, Game.Ongoing ->
        (* at max speed, step until this frame's time is used up; otherwise
           step the game time [speed] times the frame's, at most a second
           behind so a slow frame cannot snowball *)
        let deadline = Unix.gettimeofday () +. (1. /. 60.) in
        if !speed <> infinity then
          pending := Float.min 1. (!pending +. (frame *. !speed));
        let due () =
          if !speed = infinity then Unix.gettimeofday () < deadline
          else !pending >= Trainer.dt
        in
        let rec run g =
          if due () then begin
            pending := !pending -. Trainer.dt;
            match Game.step g Trainer.dt with
            | g, Game.Ongoing -> run g
            | g, o ->
                finish o;
                (g, o)
          end
          else (g, Game.Ongoing)
        in
        game := run g
    | _, _ ->
        (* show the result for a moment, then the next round, or the next
           stage once this one has played its rounds *)
        shown_over := !shown_over +. frame;
        if !shown_over > (if !speed > 1. then 0.7 else 2.) then
          if !auto && !hider_wins + !hunter_wins >= rounds_per_stage then go_to (!index + 1)
          else game := start ());
    let st, _ = stages.(!index) in
    let g, o = !game in
    Display.draw
      ~extra:(fun () ->
        List.iter (fun (s, r) -> button r (speed_label s) ~on:(s = !speed)) speed_buttons;
        draw_stage_buttons stages !index;
        draw_caption ~index:!index ~count st ~hider_wins:!hider_wins ~hunter_wins:!hunter_wins
          ~auto:!auto)
      sprites g o;
    (* Raylib reads the mouse and keyboard while drawing *)
    let pressed = Raylib.is_key_pressed in
    (match clicked (stage_buttons count) with
    | Some i -> go_to i
    | None ->
        if pressed Raylib.Key.Right || pressed Raylib.Key.N then go_to (!index + 1)
        else if pressed Raylib.Key.Left || pressed Raylib.Key.P then go_to (!index - 1)
        else if pressed Raylib.Key.R then game := start ());
    if pressed Raylib.Key.A then auto := not !auto;
    (match clicked speed_buttons with Some s -> speed := s | None -> ());
    if pressed Raylib.Key.Period then speed := Trainer.faster !speed
    else if pressed Raylib.Key.Comma then speed := Trainer.slower !speed;
    List.iter2
      (fun k s -> if pressed k then speed := s)
      Raylib.Key.[ One; Two; Three; Four ]
      Trainer.speeds;
    if pressed Raylib.Key.M then back := true
  done;
  !back
