(* Training runner: plays rounds on the --map map in a window at --speed
   times real time (the speed buttons or > and < in the window change it),
   each from random start positions, trains the PPO sides every --batch
   rounds, prints the running win rate and graphs each batch's win rate in
   the window. Closing the window quits right away without saving. *)
open Hideseek

let rounds = ref 100
let time_limit = ref 100.
let seed = ref None
let batch = ref 10
let hider_ppo = ref true
let hunter_ppo = ref true
let speed = ref 1.
let out = ref None
let input = ref None
let hider_in = ref None
let hunter_in = ref None
let python = ref None
let classic = ref false
let upgrade = ref false
let rays = ref false
let waypoint = ref false
let reset_noise = ref false
let log = ref None
let encourage = ref false
let checkpoint = ref None
let shield = ref 0.
let jitter = ref 0.
let path_shaping = ref 0.
let rules = ref Rules.current
let repeat = ref None
let noise_halflife = ref 0.
let detour = ref 0.
let freeze_hunter = ref false
let near_block = ref 0.
let near_gap = ref 0.
let carry = ref 0.

let positive name set x =
  if x <= 0 then raise (Arg.Bad (name ^ " must be greater than 0"));
  set x

(* --hider and --hunter: [set true] for ppo, [set false] for greedy *)
let side set = Arg.Symbol ([ "ppo"; "greedy" ], fun s -> set (s = "ppo"))

let speclist =
  [
    ( "--rounds",
      Arg.Int (positive "--rounds" (fun n -> rounds := n)),
      " how many rounds to play, e.g. --rounds=100 (the default)" );
    ( "--time",
      Arg.Float
        (fun t ->
          if t <= 0. then raise (Arg.Bad "--time must be greater than 0");
          time_limit := t),
      " seconds before a round is cut off, e.g. --time=100 (the default); \
       keep it well above Ppo.halflife so time left barely matters" );
    ( "--seed",
      Arg.Int (fun s -> seed := Some s),
      " seed for start positions and PPO, e.g. --seed=1 (default: random)" );
    ( "--hider",
      side (fun b -> hider_ppo := b),
      " who plays the hider, e.g. --hider=ppo (the default) or --hider=greedy" );
    ( "--hunter",
      side (fun b -> hunter_ppo := b),
      " who plays the hunter, e.g. --hunter=ppo (the default) or --hunter=greedy" );
    ( "--speed",
      Arg.Float
        (fun x ->
          (* 0 and inf both mean no waiting *)
          if Float.is_nan x || x < 0. then
            raise (Arg.Bad "--speed must be 0 (as fast as possible) or more");
          speed := if x = 0. then infinity else x),
      " game seconds per real second in the window, e.g. --speed=1 (the \
       default), --speed=5, or --speed=0 / --speed=inf for as fast as \
       possible" );
    ( "--batch",
      Arg.Int (positive "--batch" (fun n -> batch := n)),
      " rounds between PPO updates, e.g. --batch=10 (the default)" );
    ( "--out",
      Arg.String (fun f -> out := Some f),
      " file to save the trained PPO sides and seed to, e.g. --out=nn.txt \
       (default: save nothing)" );
    ( "--in",
      Arg.String (fun f -> input := Some f),
      " file saved by --out to start the PPO sides from, e.g. --in=nn.txt \
       (default: fresh networks)" );
    ( "--hider-in",
      Arg.String (fun f -> hider_in := Some f),
      " file to take the hider network from instead of --in" );
    ( "--hunter-in",
      Arg.String (fun f -> hunter_in := Some f),
      " file to take the hunter network from instead of --in" );
    ( "--python",
      Arg.String (fun c -> python := Some c),
      " command that runs python/ppo_torch.py, the PyTorch trainer, e.g. \
       --python=python3 for a python that has torch (default: uv run \
       --quiet if uv is installed, else python3)" );
    ( "--map",
      Arg.Symbol ([ "blocks"; "classic" ], fun s -> classic := s = "classic"),
      " the map to train on: blocks (the default) or classic, the original one \
       without blocks" );
    ( "--jitter",
      Arg.Float
        (fun x ->
          if Float.is_nan x || x < 0. then raise (Arg.Bad "--jitter must be 0 or more");
          jitter := x),
      " penalize each side for changing direction twice in a row, by up to \
       this fraction of the survival reward per step, e.g. --jitter=0.05 \
       (default 0: off)" );
    ( "--path-shaping",
      Arg.Float
        (fun x ->
          if Float.is_nan x || x < 0. then raise (Arg.Bad "--path-shaping must be 0 or more");
          path_shaping := x),
      " reward the hunter (and take from the hider) for each step it gets \
       closer to the hider going around walls and blocks (see \
       Trainer.play_ppo), e.g. --path-shaping=0.5 (default 0: off)" );
    ( "--rules",
      Arg.Symbol
        ( List.map (fun (r : Rules.t) -> r.name) Rules.all,
          fun n -> rules := Option.get (Rules.of_name n) ),
      " the rules to play by (see Rules): classic (hunter slower, every move \
       full speed), rebalanced (hunter faster), current (the default: \
       rebalanced, and short moves are slower), boxes (current, and \
       carrying a block does not slow the hider) or fair (boxes, and the \
       hunter only just faster: 122)" );
    ( "--near-block",
      Arg.Float
        (fun x ->
          if Float.is_nan x || x < 0. || x > 1. then
            raise (Arg.Bad "--near-block must be between 0 and 1");
          near_block := x),
      " start this fraction of rounds with the hider beside a block, half of \
       those holding it (see Spawn.near_block), e.g. --near-block=0.5 \
       (default 0)" );
    ( "--near-gap",
      Arg.Float
        (fun x ->
          if Float.is_nan x || x < 0. || x > 1. then
            raise (Arg.Bad "--near-gap must be between 0 and 1");
          near_gap := x),
      " start this fraction of rounds with the hider carrying a block into one \
       of the side gaps a block can seal, the hunter beyond it (see \
       Spawn.near_gap; block map only), e.g. --near-gap=0.5 (default 0)" );
    ( "--carry-bonus",
      Arg.Float
        (fun x ->
          if Float.is_nan x || x < 0. then raise (Arg.Bad "--carry-bonus must be 0 or more");
          carry := x),
      " pay the hider this much more survival reward (and take it from the \
       hunter) for each step it carries a block, e.g. --carry-bonus=0.25 for \
       1.25x (default 0: none)" );
    ( "--repeat",
      Arg.Int (positive "--repeat" (fun n -> repeat := Some n)),
      " decide every N steps of 0.05 s and keep moving the same way in \
       between, e.g. --repeat=4 (0.2 s; see Trainer.play_ppo). Saved with the \
       model, so the game plays it the same way (default: the --in file's, \
       else 1)" );
    ( "--noise-halflife",
      Arg.Float
        (fun x ->
          if Float.is_nan x || x < 0. then raise (Arg.Bad "--noise-halflife must be 0 or more");
          noise_halflife := x),
      " let the exploration noise carry over between decisions, forgetting \
       half of it in this many game seconds, so exploring sweeps instead of \
       shaking, e.g. --noise-halflife=0.5 (default 0: fresh noise every \
       decision)" );
    ( "--detour-bonus",
      Arg.Float
        (fun x ->
          if Float.is_nan x || x < 0. then raise (Arg.Bad "--detour-bonus must be 0 or more");
          detour := x),
      " pay the hider extra survival reward (and take it from the hunter) for \
       the detour its blocks force on the hunter, this much more in full from \
       a detour of 100 units (see Trainer.forced_detour), e.g. \
       --detour-bonus=1 (default 0: none)" );
    ( "--freeze-hunter",
      Arg.Set freeze_hunter,
      " the hunter plays its network but does not learn, so the hider trains \
       against a fixed opponent (saved unchanged with --out)" );
    ( "--upgrade",
      Arg.Set upgrade,
      " turn the V1 (pre-blocks) networks loaded into V2 networks whose best \
       moves are the same but that can see the blocks (and, for the hider, \
       grab), and learn from there" );
    ( "--rays",
      Arg.Set rays,
      " give the networks wall sensors (V3, see Ppo.observe_v3): fresh \
       networks are V3, and with --upgrade loaded V1 and V2 networks become \
       V3 networks whose best moves are the same, and learn from there" );
    ( "--waypoint",
      Arg.Set waypoint,
      " like --rays, and also show the networks which way the shortest path \
       to the opponent starts and how long it is (V4, see Ppo.observe_v4)" );
    ( "--reset-noise",
      Arg.Set reset_noise,
      " start the loaded networks' exploration noise over at a fresh network's \
       level (std 1), e.g. when the game changed since they were trained" );
    ( "--log",
      Arg.String (fun f -> log := Some f),
      " CSV file to write one row per batch to (default: \
       logs/train-DATE-TIME-seedN.csv)" );
    ( "--encourage-holding",
      Arg.Set encourage,
      " rewire the loaded V2 hider so that once it holds a block it tends to \
       keep holding it (see Ppo.encourage_holding); fresh and upgraded hiders \
       start that way already" );
    ( "--checkpoint-every",
      Arg.Int (positive "--checkpoint-every" (fun n -> checkpoint := Some n)),
      " also save the networks every N rounds, next to --out as \
       FILE.roundN.txt (and before the first round as FILE.round0.txt), e.g. \
       to keep the best one when the sides keep trading the lead" );
    ( "--shield-bonus",
      Arg.Float
        (fun x ->
          if Float.is_nan x || x < 0. then raise (Arg.Bad "--shield-bonus must be 0 or more");
          shield := x),
      " pay the hider this much extra survival reward (and take it from the \
       hunter) for each step a block lies between them, e.g. --shield-bonus=0.5 \
       for 1.5x reward while shielded (default 0: none)" );
  ]

let usage =
  "train [--rounds=N] [--time=SECONDS] [--seed=N] [--hider=ppo|greedy] \
   [--hunter=ppo|greedy] [--speed=X] [--batch=N] [--out=FILE] [--in=FILE] \
   [--hider-in=FILE] [--hunter-in=FILE] [--python=CMD] [--map=blocks|classic] \
   [--upgrade] [--rays] [--waypoint] [--reset-noise] [--log=FILE] [--encourage-holding] \
   [--checkpoint-every=N] [--shield-bonus=X] [--jitter=X] [--path-shaping=X] [--rules=classic|rebalanced|current] \
   [--repeat=N] [--noise-halflife=S] [--detour-bonus=X] [--freeze-hunter] [--near-block=P] \
   [--near-gap=P] [--carry-bonus=X]"

(* [checkpoint_name out n] is where the checkpoint after round [n] of a run
   saving to [out] goes: [out] without its extension, then .roundN.txt *)
let checkpoint_name out n = Printf.sprintf "%s.round%d.txt" (Filename.remove_extension out) n

(* the file each side's network comes from, if any *)
let hider_file () = if !hider_in <> None then !hider_in else !input
let hunter_file () = if !hunter_in <> None then !hunter_in else !input
let any_input () = List.find_opt Option.is_some [ !input; !hider_in; !hunter_in ] |> Option.join

let outcome_name = function
  | Game.Hiders_win -> "hiders win "
  | Game.Hunters_win -> "hunters win"
  | Game.Ongoing -> "ongoing    "

let pct r = 100. *. r

(* how many game seconds passed per wall-clock second; infinite if the clock
   did not move *)
let speedup ~game ~wall = if wall > 0. then game /. wall else infinity

(* the longest the window goes without a new frame: 60 frames a second *)
let frame = 1. /. 60.

(* the hunters' win rate in each batch so far, newest first; the hiders won
   the rest, since a round never ends [Ongoing] *)
let win_rates = ref []

let ink = Raylib.Color.create 0 0 128 255 (* navy, like the overlay text *)
let faint = Raylib.Color.create 0 0 128 64
let hunter_color = Raylib.Color.create 192 48 48 255 (* red, like the camel *)
let hider_color = Raylib.Color.create 0 128 0 255 (* green, like the cactus *)

(* [text s x y c] writes [s] at canvas pixel ([x], [y]) in color [c]. *)
let text s x y c = Raylib.draw_text s (int_of_float x) (int_of_float y) 20 c

(* [text_left_of s x y c] writes [s] ending just left of [x]. *)
let text_left_of s x y c =
  text s (x -. 6. -. float (Raylib.measure_text s 20)) y c

let speed_label s = if s = infinity then "max" else Printf.sprintf "%gx" s

(* one button per [Trainer.speeds], along the free part of the top bar, in
   canvas pixels *)
let speed_buttons =
  List.mapi
    (fun i s -> (s, Raylib.Rectangle.create (870. +. (74. *. float i)) 50. 64. 42.))
    Trainer.speeds

(* [draw_speed_buttons ()] draws the speed buttons, the current speed filled
   in navy *)
let draw_speed_buttons () =
  List.iter
    (fun (s, r) ->
      let on = s = !speed in
      Raylib.draw_rectangle_rounded r 0.5 8 (if on then ink else Raylib.Color.white);
      let label = speed_label s in
      let w = float (Raylib.measure_text label 20) in
      text label
        (Raylib.Rectangle.x r +. ((Raylib.Rectangle.width r -. w) /. 2.))
        (Raylib.Rectangle.y r +. 11.)
        (if on then Raylib.Color.white else ink))
    speed_buttons

(* [clicked_speed ()] is the speed of the button clicked since the last
   frame, if any *)
let clicked_speed () =
  if Raylib.is_mouse_button_pressed Raylib.MouseButton.Left then
    let p = Display.to_canvas (Raylib.get_mouse_position ()) in
    List.find_map
      (fun (s, r) -> if Raylib.check_collision_point_rec p r then Some s else None)
      speed_buttons
  else None

(* the graph's box in the STATS panel, in canvas pixels *)
let gx = 110.
let gy = 420.
let gw = 280.
let gh = 340.

(* the most points the graph draws: drawing one per batch would make each
   frame slower as training goes on, until drawing sets the training speed *)
let max_points = 100

(* [graph_points rates] is [rates] if it has at most [max_points] entries,
   else [max_points] averages of consecutive runs of [rates], in order *)
let graph_points rates =
  let n = List.length rates in
  if n <= max_points then rates
  else
    let a = Array.of_list rates in
    List.init max_points (fun k ->
        let lo = k * n / max_points and hi = (k + 1) * n / max_points in
        let sum = ref 0. in
        for i = lo to hi - 1 do
          sum := !sum +. a.(i)
        done;
        !sum /. float (hi - lo))

(* [draw_graph ()] graphs [win_rates] in the STATS panel: one point per
   batch (or per run of batches, past [max_points] of them), oldest at the
   left, hunters in red and hiders in green *)
let draw_graph () =
  let y_of r = gy +. (gh *. (1. -. r)) in
  text "Win rate per batch" 64. 340. ink;
  text "hunters" 64. 372. hunter_color;
  text "hiders" 160. 372. hider_color;
  Raylib.draw_rectangle_lines_ex (Raylib.Rectangle.create gx gy gw gh) 2. ink;
  Raylib.draw_line_ex
    (Raylib.Vector2.create gx (y_of 0.5))
    (Raylib.Vector2.create (gx +. gw) (y_of 0.5))
    2. faint;
  List.iter
    (fun r -> text_left_of (Printf.sprintf "%.0f%%" (100. *. r)) gx (y_of r -. 10.) ink)
    [ 1.; 0.5; 0. ];
  match graph_points (List.rev !win_rates) with
  | [] -> text "no batches yet" (gx +. 70.) (y_of 0.5 -. 30.) ink
  | rates ->
      let n = List.length rates in
      let x_of i =
        if n = 1 then gx +. (gw /. 2.) else gx +. (gw *. float i /. float (n - 1))
      in
      (* [series f c] draws [f r] for each rate [r] as dots joined by lines *)
      let series f c =
        let points =
          List.mapi (fun i r -> Raylib.Vector2.create (x_of i) (y_of (f r))) rates
        in
        ignore
          (List.fold_left
             (fun prev p ->
               Option.iter (fun q -> Raylib.draw_line_ex q p 3. c) prev;
               Raylib.draw_circle_v p 4. c;
               Some p)
             None points)
      in
      series (fun r -> 1. -. r) hider_color;
      series Fun.id hunter_color

(* the game and outcome last drawn, so the window can keep showing them
   after training ends *)
let last_frame = ref None

(* [draw_frame sprites g o] draws [g] and [o] with the speed buttons and the
   win rate graph *)
let draw_frame sprites g o =
  Display.draw
    ~extra:(fun () ->
      draw_speed_buttons ();
      draw_graph ())
    sprites g o;
  last_frame := Some (g, o)

(* [show sprites t0 time_limit] is the [on_step] for a round that started at
   wall-clock time [t0]: it waits until the game is no more than --speed
   times ahead of the wall clock, then draws a frame if one is due. After
   each frame, a speed button sets --speed, and > and < step it through
   [Trainer.speeds]. Quits the
   program if the window was closed. *)
let show sprites t0 time_limit =
  let last_draw = ref neg_infinity in
  (* the wall-clock time and game seconds played when the pacing restarted:
     at the start of the round and whenever the speed changes *)
  let anchor = ref (t0, 0.) in
  fun g o ->
    if Raylib.window_should_close () then begin
      Display.unload_sprites sprites;
      Raylib.close_window ();
      exit 0
    end;
    let played = time_limit -. Game.time_left g in
    let wall0, played0 = !anchor in
    let ahead = wall0 +. ((played -. played0) /. !speed) -. Unix.gettimeofday () in
    if ahead > 0. then Unix.sleepf ahead;
    let now = Unix.gettimeofday () in
    if now -. !last_draw >= frame || o <> Game.Ongoing then begin
      draw_frame sprites g o;
      last_draw := now;
      (* Raylib reads the mouse and keyboard while drawing, so a click or
         key press is seen once per frame; > and < are shift+period and
         shift+comma *)
      let s =
        match clicked_speed () with
        | Some s -> s
        | None ->
            if Raylib.is_key_pressed Raylib.Key.Period then Trainer.faster !speed
            else if Raylib.is_key_pressed Raylib.Key.Comma then Trainer.slower !speed
            else !speed
      in
      if s <> !speed then begin
        speed := s;
        anchor := (Unix.gettimeofday (), played);
        Printf.printf "speed x%g\n%!" s
      end
    end

let fail msg =
  prerr_endline ("train: " ^ msg);
  prerr_endline usage;
  exit 2

let version_name = function Ppo.V1 -> "V1" | Ppo.V2 -> "V2" | Ppo.V3 -> "V3" | Ppo.V4 -> "V4"

(* the agent a side starts from: [None] if it is greedy, otherwise the one in
   [loaded] (upgraded to V2, or V3 with --rays, if --upgrade) or a fresh one
   for --map: V3 with --rays, else V1 on the classic map and V2 on the block
   map; only the hider can grab, and only on the block map *)
let start_agent rng name ~ppo ~loaded =
  let grab = name = "hider" in
  let target = if !waypoint then Ppo.V4 else if !rays then Ppo.V3 else Ppo.V2 in
  match (ppo, loaded) with
  | false, None -> None
  | false, Some _ ->
      Printf.printf "note: %s is greedy, ignoring its network in --in\n" name;
      None
  | true, Some ag -> (
      let ag = if !reset_noise then Ppo.reset_noise ag else ag in
      match (!upgrade, Ppo.version ag) with
      | true, v when Ppo.rank v < Ppo.rank target ->
          Printf.printf "upgraded the %s network from %s to %s\n" name (version_name v)
            (version_name target);
          Some (Ppo.upgrade ~grab ~target rng ag)
      | true, v ->
          Printf.printf "note: the %s network is already %s, nothing to upgrade\n" name
            (version_name v);
          Some ag
      | false, (Ppo.V2 | Ppo.V3 | Ppo.V4) when !encourage && Ppo.grabs ag ->
          Printf.printf "rewired the %s network to keep holding blocks\n" name;
          Some (Ppo.encourage_holding ag)
      | false, Ppo.V1 when not !classic ->
          Printf.printf
            "note: the %s network is V1, so it cannot see blocks or grab; add \
             --upgrade to teach it\n"
            name;
          Some ag
      | false, _ -> Some ag)
  | true, None ->
      if (if grab then hider_file () else hunter_file ()) <> None then
        Printf.printf "note: the file has no %s network, starting it fresh\n" name;
      if !rays || !waypoint then Some (Ppo.init ~version:target ~grab:(grab && not !classic) rng)
      else if !classic then Some (Ppo.init rng)
      else Some (Ppo.init ~version:Ppo.V2 ~grab rng)

let () =
  Arg.parse (Arg.align speclist)
    (fun a -> raise (Arg.Bad ("unexpected argument " ^ a)))
    usage;
  if !upgrade && any_input () = None then fail "--upgrade needs --in, --hider-in or --hunter-in";
  if !checkpoint <> None && !out = None then fail "--checkpoint-every needs --out";
  (try
     Trainer.check_files ~hider_ppo:!hider_ppo ~hunter_ppo:!hunter_ppo ~out:!out
       ~input:(any_input ())
   with Invalid_argument m -> fail m);
  (* every file named, loaded once each, so a bad one fails right away *)
  let files = List.sort_uniq compare (List.filter_map Fun.id [ !input; !hider_in; !hunter_in ]) in
  let loaded =
    List.map
      (fun f -> (f, try Weights.load f with Sys_error m | Failure m -> fail m))
      files
  in
  let seed =
    match !seed with
    | Some s -> s
    | None -> Random.State.bits (Random.State.make_self_init ())
  in
  (* --repeat, or the first file's (--in, else --hider-in, else
     --hunter-in), else 1 *)
  let repeat =
    match (!repeat, any_input ()) with
    | Some n, _ -> n
    | None, Some f -> (List.assoc f loaded : Weights.t).repeat
    | None, None -> 1
  in
  let side_name b = if b then "ppo" else "greedy" in
  let file_opt name = function None -> "" | Some f -> Printf.sprintf " --%s=%s" name f in
  (* the options as given on the command line, so the run can be repeated *)
  Printf.printf
    "train --rounds=%d --time=%g --seed=%d --hider=%s --hunter=%s --speed=%g \
     --batch=%d%s%s%s%s --map=%s%s%s --shield-bonus=%g --jitter=%g --path-shaping=%g --rules=%s \
     --repeat=%d --noise-halflife=%g --detour-bonus=%g --carry-bonus=%g --near-block=%g \
     --near-gap=%g%s  (dt %g s)\n\
     %!"
    !rounds !time_limit seed (side_name !hider_ppo) (side_name !hunter_ppo) !speed !batch
    (file_opt "out" !out) (file_opt "in" !input) (file_opt "hider-in" !hider_in)
    (file_opt "hunter-in" !hunter_in)
    (if !classic then "classic" else "blocks")
    (if !upgrade then " --upgrade" else "")
    ((if !rays then " --rays" else "") ^ if !waypoint then " --waypoint" else "")
    !shield !jitter !path_shaping !rules.name repeat !noise_halflife !detour !carry !near_block
    !near_gap
    (if !freeze_hunter then " --freeze-hunter" else "")
    Trainer.dt;
  if !freeze_hunter && not !hunter_ppo then fail "--freeze-hunter needs --hunter=ppo";
  List.iter
    (fun (f, (w : Weights.t)) -> Printf.printf "loaded %s (saved by a run with --seed=%d)\n" f w.seed)
    loaded;
  (* the PyTorch process that does the updates; started before the window
     so a missing torch fails fast *)
  let backend =
    if !hider_ppo || !hunter_ppo then (
      try Some (Torch_backend.start ?python:!python ~script:"python/ppo_torch.py" ())
      with Failure m -> fail m)
    else None
  in
  (* same window setup as bin/main.ml, without a target FPS so drawing never
     waits; [show] does the pacing *)
  Raylib.set_config_flags Raylib.ConfigFlags.window_resizable;
  Raylib.init_window 800 650 "hideseek training";
  Raylib.set_exit_key Raylib.Key.Q;
  let sprites = Display.load_sprites () in
  let rng = Random.State.make [| seed |] in
  let from_file file pick =
    Option.bind file (fun f -> pick (List.assoc f loaded : Weights.t))
  in
  let hider =
    start_agent rng "hider" ~ppo:!hider_ppo
      ~loaded:(from_file (hider_file ()) (fun w -> w.hider))
  in
  let hunter =
    start_agent rng "hunter" ~ppo:!hunter_ppo
      ~loaded:(from_file (hunter_file ()) (fun w -> w.hunter))
  in
  let hider = Option.map Ppo.learner hider and hunter = Option.map Ppo.learner hunter in
  (* the CSV log: one row per batch, after its update *)
  let log_file =
    match !log with
    | Some f -> f
    | None ->
        let t = Unix.localtime (Unix.time ()) in
        (try Unix.mkdir "logs" 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
        Printf.sprintf "logs/train-%04d%02d%02d-%02d%02d%02d-seed%d.csv" (t.tm_year + 1900)
          (t.tm_mon + 1) t.tm_mday t.tm_hour t.tm_min t.tm_sec seed
  in
  let log_oc = try open_out log_file with Sys_error m -> fail m in
  Printf.fprintf log_oc "# %s (seed %d)\n" (String.concat " " (Array.to_list Sys.argv)) seed;
  let side name =
    List.map (fun c -> name ^ "_" ^ c)
      [ "policy_loss"; "value_loss"; "asym_policy"; "asym_value"; "noise_x"; "noise_y" ]
  in
  output_string log_oc
    (String.concat ","
       ([
          "round"; "batch_rounds"; "hider_win_rate"; "hunter_win_rate"; "avg_survival_s";
          "carry_rate"; "grabs_per_round"; "hider_grab_asks"; "shield_rate";
        ]
       @ side "hider" @ side "hunter" @ [ "update_s"; "wall_s" ])
    ^ "\n");
  let log_row cols =
    output_string log_oc (String.concat "," cols ^ "\n");
    flush log_oc
  in
  Printf.printf "logging every batch to %s\n%!" log_file;
  let f4 = Printf.sprintf "%.4f" in
  let opt f = function Some x -> f x | None -> "" in
  (* a side's losses and exploration noise after an update, or blanks *)
  let side_cols = function
    | Some (l, (p, v), (sp, sv)) ->
        let n = Ppo.noise (Ppo.agent l) in
        List.map f4 [ p; v; sp; sv; n.(0); n.(1) ]
    | None -> List.init 6 (fun _ -> "")
  in
  let run_start = Unix.gettimeofday () in
  (* round 0: the networks before any training, to compare checkpoints with *)
  (match (!checkpoint, !out) with
  | Some _, Some f ->
      let file = checkpoint_name f 0 in
      Weights.save file
        { seed; repeat; hider = Option.map Ppo.agent hider; hunter = Option.map Ppo.agent hunter };
      Printf.printf "checkpoint: %s\n%!" file
  | _ -> ());
  let batch_watch = ref (Trainer.watch ()) in
  (* [hider_xp] and [hunter_xp] are the experience since the last update,
     [survived] the lengths of the rounds since then and [batch_tally] who
     won them *)
  let rec loop i hider hunter hider_xp hunter_xp survived batch_tally tally game_total
      wall_total =
    if i > !rounds then (hider, hunter, tally, game_total, wall_total)
    else
      let w =
        Spawn.randomize rng (Rules.apply !rules (if !classic then World.classic else World.default))
      in
      (* --near-block: draws nothing from [rng] when off, so runs without it
         repeat exactly *)
      let w =
        if !near_block > 0. && Random.State.float rng 1. < !near_block then
          Spawn.near_block ~hold:(Random.State.bool rng) rng w
        else w
      in
      (* --near-gap: likewise draws nothing when off *)
      let w =
        if (not !classic) && !near_gap > 0. && Random.State.float rng 1. < !near_gap then
          Spawn.near_gap rng w
        else w
      in
      let t0 = Unix.gettimeofday () in
      Trainer.start_round !batch_watch;
      let show = show sprites t0 !time_limit in
      let o, secs, (ex : Trainer.experience) =
        Trainer.play_ppo
          ~on_step:(fun g o ->
            Trainer.count_step !batch_watch g o;
            show g o)
          ~shield:!shield ~detour:!detour ~carry:!carry ~jitter:!jitter ~path_shaping:!path_shaping ~repeat
          ~noise_halflife:!noise_halflife ~rules:!rules rng ~time_limit:!time_limit
          ~hider:(Option.map Ppo.agent hider) ~hunter:(Option.map Ppo.agent hunter) w
      in
      let wall = Unix.gettimeofday () -. t0 in
      let tally = Trainer.record tally o in
      let batch_tally = Trainer.record batch_tally o in
      Printf.printf
        "round %d/%d: %s in %5.2f s | hiders %5.1f%% hunters %5.1f%% | x%.1f\n%!"
        i !rounds (outcome_name o) secs
        (pct (Trainer.hider_rate tally))
        (pct (Trainer.hunter_rate tally))
        (speedup ~game:secs ~wall);
      let hider_xp = ex.hider :: hider_xp and hunter_xp = ex.hunter :: hunter_xp in
      let survived = secs :: survived in
      if i mod !batch = 0 || i = !rounds then begin
        win_rates := Trainer.hunter_rate batch_tally :: !win_rates;
        let n = List.length survived in
        Printf.printf "  rounds %d-%d: average survival %.2f s\n%!" (i - n + 1) i
          (List.fold_left ( +. ) 0. survived /. float n);
        (* the updated learner and its losses on the batch it learned from *)
        let update l xp =
          Option.map
            (fun l ->
              let samples = Array.concat (List.rev xp) in
              let l = Ppo.update (Option.get backend) rng l samples in
              (l, Ppo.losses l samples, Ppo.symmetry_loss l samples))
            l
        in
        let t0 = Unix.gettimeofday () in
        let hider_u = update hider hider_xp in
        let hunter_u = if !freeze_hunter then None else update hunter hunter_xp in
        let learner = Option.map (fun (l, _, _) -> l) in
        let hider = learner hider_u in
        let hunter = if !freeze_hunter then hunter else learner hunter_u in
        if hider <> None || hunter <> None then begin
          Printf.printf "  updated after round %d in %.2f s\n%!" i
            (Unix.gettimeofday () -. t0);
          let report name =
            Option.iter (fun (_, (p, v), (sp, sv)) ->
                Printf.printf
                  "    %-6s policy loss %9.4f | value loss %12.4f | asymmetry policy %8.4f value %8.4f\n%!"
                  name p v sp sv)
          in
          report "hider" hider_u;
          report "hunter" hunter_u
        end;
        let update_s = Unix.gettimeofday () -. t0 in
        let watch = !batch_watch in
        Printf.printf
          "  hider carried a block %.1f%% of steps, %.2f grabs per round, shielded %.1f%% of steps\n%!"
          (pct (Trainer.carry_rate watch)) (Trainer.grabs_per_round watch)
          (pct (Trainer.shield_rate watch));
        (* the share of hider decisions that asked to grab *)
        let grab_asks =
          match Array.concat hider_xp with
          | [||] -> None
          | s when Array.length s.(0).Ppo.act = 3 ->
              Some
                (Array.fold_left (fun acc (x : Ppo.sample) -> acc +. x.act.(2)) 0. s
                /. float (Array.length s))
          | _ -> None
        in
        log_row
          ([
             string_of_int i;
             string_of_int n;
             f4 (Trainer.hider_rate batch_tally);
             f4 (Trainer.hunter_rate batch_tally);
             f4 (List.fold_left ( +. ) 0. survived /. float n);
             f4 (Trainer.carry_rate watch);
             f4 (Trainer.grabs_per_round watch);
             opt f4 grab_asks;
             f4 (Trainer.shield_rate watch);
           ]
          @ side_cols hider_u @ side_cols hunter_u
          @ [ f4 update_s; f4 (Unix.gettimeofday () -. run_start) ]);
        batch_watch := Trainer.watch ();
        (match (!checkpoint, !out) with
        | Some every, Some f when i mod every = 0 && i < !rounds ->
            let file = checkpoint_name f i in
            Weights.save file
              { seed; repeat; hider = Option.map Ppo.agent hider; hunter = Option.map Ppo.agent hunter };
            Printf.printf "  checkpoint: %s\n%!" file
        | _ -> ());
        loop (i + 1) hider hunter [] [] [] Trainer.empty tally (game_total +. secs)
          (wall_total +. wall)
      end
      else
        loop (i + 1) hider hunter hider_xp hunter_xp survived batch_tally tally
          (game_total +. secs) (wall_total +. wall)
  in
  let hider, hunter, tally, game_total, wall_total =
    loop 1 hider hunter [] [] [] Trainer.empty Trainer.empty 0. 0.
  in
  Printf.printf
    "after %d rounds: hiders %d (%.1f%%), hunters %d (%.1f%%) | average \
     survival %.2f s | x%.1f overall\n"
    (Trainer.rounds tally) (Trainer.hider_wins tally)
    (pct (Trainer.hider_rate tally))
    (Trainer.hunter_wins tally)
    (pct (Trainer.hunter_rate tally))
    (game_total /. float (Trainer.rounds tally))
    (speedup ~game:game_total ~wall:wall_total);
  close_out log_oc;
  Printf.printf "log: %s\n" log_file;
  Option.iter Torch_backend.stop backend;
  (match !out with
  | Some f ->
      Weights.save f
        { seed; repeat; hider = Option.map Ppo.agent hider; hunter = Option.map Ppo.agent hunter };
      Printf.printf "saved to %s\n" f
  | None ->
      if !hider_ppo || !hunter_ppo then
        print_endline "no --out given, so the trained networks were not saved");
  (* everything is saved, so keep showing the last round and the final graph
     until the window is closed *)
  print_endline "training done: close the window or press Q to quit";
  Raylib.set_target_fps 30;
  (* drawing is what reads window events, so only wait if there is a frame *)
  Option.iter
    (fun (g, o) ->
      while not (Raylib.window_should_close ()) do
        draw_frame sprites g o
      done)
    !last_frame;
  Display.unload_sprites sprites;
  Raylib.close_window ()
