open OUnit2
open Hideseek

(* ---------- helpers ---------- *)

(* speed 600 and dt 1/60 means one call to move covers exactly 10 px *)
let dt = 1. /. 60.
let step_len = 10.
let diag = step_len /. sqrt 2.

let mk ?(id = 0) ?(role = Entity.Hider) ?(size = 10.) ?(speed = 600.) x y =
  Entity.{ id; role; pos = Vec2d.{ x; y }; size; speed; alive = true }

let v x y = Vec2d.{ x; y }
let right = v 1. 0.
let left = v (-1.) 0.
let up = v 0. (-1.)
let down = v 0. 1.

let feq a b = Float.abs (a -. b) < 1e-6

let assert_pos ~x ~y (e : Entity.t) =
  assert_equal ~cmp:feq ~printer:string_of_float ~msg:"x" x e.pos.x;
  assert_equal ~cmp:feq ~printer:string_of_float ~msg:"y" y e.pos.y

(* ---------- Vec2d ---------- *)

let assert_vec ~x ~y (p : Vec2d.t) =
  assert_equal ~cmp:feq ~printer:string_of_float ~msg:"x" x p.x;
  assert_equal ~cmp:feq ~printer:string_of_float ~msg:"y" y p.y

let vec2d_tests =
  [
    ("sub" >:: fun _ -> assert_vec ~x:(-2.) ~y:5. (Vec2d.sub (v 1. 7.) (v 3. 2.)));
    ("sub self is zero" >:: fun _ -> assert_vec ~x:0. ~y:0. (Vec2d.sub (v 4. 4.) (v 4. 4.)));
    ( "dist 3-4-5" >:: fun _ ->
      assert_equal ~cmp:feq ~printer:string_of_float 5. (Vec2d.dist (v 1. 1.) (v 4. 5.)) );
    ( "dist is symmetric" >:: fun _ ->
      assert_equal ~cmp:feq ~printer:string_of_float 5. (Vec2d.dist (v 4. 5.) (v 1. 1.)) );
    ( "dist to self is 0" >:: fun _ ->
      assert_equal ~cmp:feq ~printer:string_of_float 0. (Vec2d.dist (v 2. 3.) (v 2. 3.)) );
  ]

(* ---------- Rect ---------- *)

let rect_tests =
  [
    ( "center of a square" >:: fun _ ->
      assert_vec ~x:15. ~y:25. (Rect.center Rect.{ pos = v 10. 20.; w = 10.; h = 10. }) );
    ( "center of a non-square" >:: fun _ ->
      assert_vec ~x:20. ~y:3. (Rect.center Rect.{ pos = v 0. 0.; w = 40.; h = 6. }) );
  ]

(* ---------- Physics.move ---------- *)

let wall = Rect.{ pos= { x = 100.; y = 0.;}; w = 20.; h = 200. } (* vertical, x 100..120 *)
let floor = Rect.{ pos= { x = 0.; y = 100.;}; w = 200.; h = 20. } (* horizontal, y 100..120 *)

(* same x range as [wall] but far below the entity *)
let far_wall = Rect.{ pos = {x = 100.; y = 300.;}; w = 20.; h = 100. }

let move_test name walls e dir ~x ~y =
  name >:: fun _ -> assert_pos ~x ~y (Physics.move walls e dir dt)

let physics_tests =
  [
    (* partition: direction, open space *)
    move_test "right, no walls" [] (mk 0. 0.) right ~x:10. ~y:0.;
    move_test "left, no walls" [] (mk 0. 0.) left ~x:(-10.) ~y:0.;
    move_test "up, no walls" [] (mk 0. 0.) up ~x:0. ~y:(-10.);
    move_test "down, no walls" [] (mk 0. 0.) down ~x:0. ~y:10.;
    move_test "zero dir stays put" [] (mk 5. 5.) Vec2d.zero ~x:5. ~y:5.;
    move_test "diagonal is not faster" [] (mk 0. 0.) (v 1. 1.) ~x:diag ~y:diag;
    move_test "long dir is capped at full speed" [] (mk 0. 0.) (v 5. 0.) ~x:10. ~y:0.;
    move_test "short dir moves that fraction" [] (mk 0. 0.) (v 0.25 0.) ~x:2.5 ~y:0.;
    move_test "short diagonal moves that fraction" [] (mk 0. 0.) (v 0.3 0.4) ~x:3. ~y:4.;
    move_test "tiny dir barely moves" [] (mk 0. 0.) (v 0. (-0.01)) ~x:0. ~y:(-0.1);
    (* partition: which side of the wall you hit; should end flush *)
    move_test "right into wall" [ wall ] (mk 85. 50.) right ~x:90. ~y:50.;
    move_test "left into wall" [ wall ] (mk 125. 50.) left ~x:120. ~y:50.;
    move_test "down into floor" [ floor ] (mk 50. 85.) down ~x:50. ~y:90.;
    move_test "up into floor" [ floor ] (mk 50. 125.) up ~x:50. ~y:120.;
    (* boundary cases *)
    move_test "already flush, push in" [ wall ] (mk 90. 50.) right ~x:90. ~y:50.;
    move_test "already flush, move away" [ wall ] (mk 90. 50.) left ~x:80. ~y:50.;
    move_test "wall in x range but not y" [ far_wall ] (mk 95. 50.) right ~x:105.
      ~y:50.;
    (* both axes at once *)
    move_test "slide along wall" [ wall ] (mk 85. 50.) (v 1. 1.) ~x:90.
      ~y:(50. +. diag);
    move_test "stop in corner" [ wall; floor ] (mk 85. 85.) (v 1. 1.) ~x:90. ~y:90.;
  ]

(* ---------- Game.step ---------- *)

let hunter = mk ~id:1 ~role:Entity.Hunter 50. 50.
(* long enough that no test runs out of time unless it means to *)
let long = 1000.

let world ?(walls = []) ?(hunters = [ hunter ]) hider =
  World.init ~walls ~entities:(hider :: hunters)

(* the first hider; most tests have exactly one *)
let first_hider w = List.hd (World.hiders w)

(* a test-only strategy: every hunter always walks left *)
module Left : Strategy.S = struct
  let decide _ _ = Strategy.move left
end

(* a test-only strategy that always heads in [dir] *)
let toward dir : (module Strategy.S) =
  (module struct
    let decide _ _ = Strategy.move dir
  end)

(* one step where every hider heads in [dir] and every hunter uses [strat] *)
let step ?(strat = (module Strategy.Stay : Strategy.S)) w dir =
  let strat_of (e : Entity.t) =
    match e.role with Entity.Hider -> toward dir | Entity.Hunter -> strat
  in
  let g = Game.init ~time_limit:long w (List.map strat_of (World.entities w)) in
  let g, o = Game.step g dt in
  (Game.world g, o)

let string_of_outcome = function
  | Game.Hunters_win -> "Hunters_win"
  | Game.Hiders_win -> "Hiders_win"
  | Game.Ongoing -> "Ongoing"

let assert_outcome expected actual =
  assert_equal ~printer:string_of_outcome expected actual

let game_tests =
  [
    ( "no input means no movement" >:: fun _ ->
      let w, o = step (world (mk 0. 0.)) Vec2d.zero in
      assert_pos ~x:0. ~y:0. (first_hider w);
      assert_outcome Game.Ongoing o );
    ( "input moves the hider, Stay hunter stays" >:: fun _ ->
      let w, _ = step (world (mk 0. 0.)) right in
      assert_pos ~x:10. ~y:0. (first_hider w);
      assert_pos ~x:50. ~y:50. (List.hd (World.hunters w)) );
    ( "step uses the world's walls" >:: fun _ ->
      let w, _ = step (world ~walls:[ wall ] ~hunters:[] (mk 85. 50.)) right in
      assert_pos ~x:90. ~y:50. (first_hider w) );
    ( "hider overlapping hunter dies" >:: fun _ ->
      let w, o = step (world (mk 55. 55.)) Vec2d.zero in
      assert_bool "hider should be dead" (not (first_hider w).alive);
      assert_outcome Game.Hunters_win o );
    ( "hider moving into hunter dies" >:: fun _ ->
      let _, o = step (world (mk 35. 50.)) right in
      assert_outcome Game.Hunters_win o );
    ( "flush against hunter is not a touch" >:: fun _ ->
      let w, o = step (world (mk 40. 50.)) Vec2d.zero in
      assert_bool "hider should be alive" (first_hider w).alive;
      assert_outcome Game.Ongoing o );
    ( "touching any one of several hunters kills" >:: fun _ ->
      let far = mk ~id:2 ~role:Entity.Hunter 300. 300. in
      let _, o = step (world ~hunters:[ far; hunter ] (mk 55. 55.)) Vec2d.zero in
      assert_outcome Game.Hunters_win o );
    ( "dead hider does not move and hunters have won" >:: fun _ ->
      let dead = { (mk 0. 0.) with alive = false } in
      let w, o = step (world ~hunters:[] dead) right in
      assert_pos ~x:0. ~y:0. (first_hider w);
      assert_outcome Game.Hunters_win o );
    ( "hunters move using the strategy" >:: fun _ ->
      let w, _ = step ~strat:(module Left) (world (mk 0. 200.)) Vec2d.zero in
      assert_pos ~x:40. ~y:50. (List.hd (World.hunters w)) );
    ( "hunter walking into a standing hider kills" >:: fun _ ->
      let _, o = step ~strat:(module Left) (world (mk 35. 50.)) Vec2d.zero in
      assert_outcome Game.Hunters_win o );
    ( "input moves every hider" >:: fun _ ->
      let h2 = mk ~id:2 0. 100. in
      let w = World.init ~walls:[] ~entities:[ mk 0. 0.; h2 ] in
      let w, _ = step w right in
      match World.hiders w with
      | [ a; b ] -> assert_pos ~x:10. ~y:0. a; assert_pos ~x:10. ~y:100. b
      | _ -> assert_failure "expected two hiders" );
    ( "one of two hiders caught: game goes on" >:: fun _ ->
      let safe = mk ~id:2 300. 300. in
      let w = World.init ~walls:[] ~entities:[ mk 55. 55.; safe; hunter ] in
      let w, o = step w Vec2d.zero in
      let alive = List.map (fun (e : Entity.t) -> e.alive) (World.hiders w) in
      assert_equal ~printer:(fun l -> String.concat "," (List.map string_of_bool l)) [ false; true ] alive;
      assert_outcome Game.Ongoing o );
    ( "all hiders caught: hunters win" >:: fun _ ->
      let h2 = mk ~id:2 45. 45. in
      let w = World.init ~walls:[] ~entities:[ mk 55. 55.; h2; hunter ] in
      let _, o = step w Vec2d.zero in
      assert_outcome Game.Hunters_win o );
    ( "each entity uses its own strategy" >:: fun _ ->
      let h2 = mk ~id:2 ~role:Entity.Hunter 200. 200. in
      let w = World.init ~walls:[] ~entities:[ mk 0. 0.; hunter; h2 ] in
      let g =
        Game.init ~time_limit:long w [ toward down; (module Left); (module Strategy.Stay) ]
      in
      let g, _ = Game.step g dt in
      match World.entities (Game.world g) with
      | [ a; b; c ] ->
          assert_pos ~x:0. ~y:10. a;
          assert_pos ~x:40. ~y:50. b;
          assert_pos ~x:200. ~y:200. c
      | _ -> assert_failure "expected three entities" );
    ( "init rejects too few strategies" >:: fun _ ->
      assert_raises
        (Invalid_argument "Game.init: need exactly one strategy per entity")
        (fun () -> Game.init ~time_limit:long (world (mk 0. 0.)) [ toward right ]) );
    ( "init rejects too many strategies" >:: fun _ ->
      let s = (module Strategy.Stay : Strategy.S) in
      assert_raises
        (Invalid_argument "Game.init: need exactly one strategy per entity")
        (fun () -> Game.init ~time_limit:long (world ~hunters:[] (mk 0. 0.)) [ s; s ]) );
    ( "everyone decides from the same snapshot" >:: fun _ ->
      (* the hunter heads for where the first hider is; if it saw the hider
         after its move it would head diagonally instead of straight down *)
      let chase : (module Strategy.S) =
        (module struct
          let decide w (e : Entity.t) =
            let h = List.hd (World.hiders w) in
            Strategy.move (Vec2d.add h.pos (Vec2d.scale (-1.) e.pos))
        end)
      in
      let u = mk ~id:1 ~role:Entity.Hunter 0. 0. in
      let w = World.init ~walls:[] ~entities:[ mk 0. 100.; u ] in
      let g, _ = Game.step (Game.init ~time_limit:long w [ toward right; chase ]) dt in
      assert_pos ~x:0. ~y:10. (List.hd (World.hunters (Game.world g))) );
    ( "dead hunter does not move" >:: fun _ ->
      let dead = { hunter with alive = false } in
      let w, _ = step ~strat:(module Left) (world ~hunters:[ dead ] (mk 0. 200.)) Vec2d.zero in
      assert_pos ~x:50. ~y:50. (List.hd (World.hunters w)) );
    ( "default world starts in play" >:: fun _ ->
      let _, o = step World.default Vec2d.zero in
      assert_outcome Game.Ongoing o );
  ]

(* ---------- Game timer ---------- *)

(* a game where every hider heads in [dir] and every hunter stays *)
let timed ~time_limit ?(dir = Vec2d.zero) w =
  let strat_of (e : Entity.t) =
    match e.role with
    | Entity.Hider -> toward dir
    | Entity.Hunter -> (module Strategy.Stay : Strategy.S)
  in
  Game.init ~time_limit w (List.map strat_of (World.entities w))

let assert_time expected g =
  assert_equal ~cmp:feq ~printer:string_of_float ~msg:"time_left" expected
    (Game.time_left g)

let timer_tests =
  [
    ( "time_left starts at the limit" >:: fun _ ->
      assert_time 5. (timed ~time_limit:5. (world (mk 0. 0.))) );
    ( "time_left counts down by dt" >:: fun _ ->
      let g, _ = Game.step (timed ~time_limit:5. (world (mk 0. 0.))) dt in
      assert_time (5. -. dt) g );
    ( "time_left never goes below 0" >:: fun _ ->
      let g, _ = Game.step (timed ~time_limit:(dt /. 2.) (world (mk 0. 0.))) dt in
      assert_time 0. g );
    ( "step that uses up the time still reports Ongoing" >:: fun _ ->
      let _, o = Game.step (timed ~time_limit:dt (world (mk 0. 0.))) dt in
      assert_outcome Game.Ongoing o );
    ( "hiders win on the step after time runs out" >:: fun _ ->
      let g, _ = Game.step (timed ~time_limit:dt (world (mk 0. 0.))) dt in
      let _, o = Game.step g dt in
      assert_outcome Game.Hiders_win o );
    ( "nobody moves once time is up" >:: fun _ ->
      let g = timed ~time_limit:dt ~dir:right (world ~hunters:[] (mk 0. 0.)) in
      let g, _ = Game.step g dt in
      let g, _ = Game.step g dt in
      assert_pos ~x:10. ~y:0. (first_hider (Game.world g)) );
    ( "catch on the step that uses up the time: hunters win" >:: fun _ ->
      let _, o = Game.step (timed ~time_limit:dt (world (mk 55. 55.))) dt in
      assert_outcome Game.Hunters_win o );
    ( "hunters who already won stay winners after time is up" >:: fun _ ->
      let g, _ = Game.step (timed ~time_limit:dt (world (mk 55. 55.))) dt in
      let _, o = Game.step g dt in
      assert_outcome Game.Hunters_win o );
    ( "init rejects a zero time limit" >:: fun _ ->
      assert_raises (Invalid_argument "Game.init: time_limit must be positive")
        (fun () -> timed ~time_limit:0. (world (mk 0. 0.))) );
    ( "init rejects a negative time limit" >:: fun _ ->
      assert_raises (Invalid_argument "Game.init: time_limit must be positive")
        (fun () -> timed ~time_limit:(-1.) (world (mk 0. 0.))) );
  ]

(* ---------- Display ---------- *)

let display_tests =
  let g = timed ~time_limit:5. (World.init ~walls:[] ~entities:[ mk 1. 2. ]) in
  [
    ( "render shows entities, time left, then status" >:: fun _ ->
      assert_equal ~printer:Fun.id "Hider 0: (1.0, 2.0)\nTime left: 5.0\nStatus: Ongoing"
        (Display.render g Game.Ongoing) );
    ( "time left is shown with one decimal" >:: fun _ ->
      let g, _ = Game.step g 1.3 in
      assert_equal ~printer:Fun.id "Hider 0: (1.0, 2.0)\nTime left: 3.7\nStatus: Ongoing"
        (Display.render g Game.Ongoing) );
  ]

(* ---------- World ---------- *)

let world_tests =
  let h0 = mk ~id:0 0. 0. and u1 = mk ~id:1 ~role:Entity.Hunter 0. 0. in
  let h2 = mk ~id:2 0. 0. in
  let w = World.init ~walls:[] ~entities:[ h0; u1; h2 ] in
  let ids es = List.map (fun (e : Entity.t) -> e.id) es in
  let ids_test name expected es =
    name >:: fun _ ->
    assert_equal ~printer:(fun l -> String.concat "," (List.map string_of_int l))
      expected (ids es)
  in
  [
    ids_test "entities keeps order" [ 0; 1; 2 ] (World.entities w);
    ids_test "hiders" [ 0; 2 ] (World.hiders w);
    ids_test "hunters" [ 1 ] (World.hunters w);
    ids_test "entities_by_role Hider" [ 0; 2 ] (World.entities_by_role w Entity.Hider);
    ids_test "no hunters" [] (World.hunters (World.init ~walls:[] ~entities:[ h0 ]));
    ( "default hunter is slightly faster than the hider" >:: fun _ ->
      let w = World.default in
      let hider = List.hd (World.hiders w) and hunter = List.hd (World.hunters w) in
      assert_equal ~cmp:feq ~printer:string_of_float 120. hider.speed;
      assert_equal ~cmp:feq ~printer:string_of_float 126. hunter.speed );
  ]

(* ---------- Strategy ---------- *)

let strategy_tests =
  [
    ( "Stay never moves" >:: fun _ ->
      let w = World.default in
      let { Strategy.dir; grab } = Strategy.Stay.decide w (List.hd (World.hunters w)) in
      assert_bool "no grab" (not grab);
      assert_equal ~cmp:feq ~printer:string_of_float ~msg:"x" 0. dir.x;
      assert_equal ~cmp:feq ~printer:string_of_float ~msg:"y" 0. dir.y );
  ]

(* ---------- Spawn ---------- *)

let positions w = List.map (fun (e : Entity.t) -> (e.pos.x, e.pos.y)) (World.entities w)
let spawn seed = Spawn.randomize (Random.State.make [| seed |]) World.default
let seeds = List.init 200 Fun.id

(* [for_all_spawns f] checks [f] on the default world spawned from many seeds *)
let for_all_spawns f = List.iter (fun seed -> f seed (spawn seed)) seeds

let center (e : Entity.t) = Rect.center (Entity.hitbox e)

let spawn_tests =
  [
    ( "same seed gives the same positions" >:: fun _ ->
      assert_equal (positions (spawn 7)) (positions (spawn 7)) );
    ( "different seeds give different positions" >:: fun _ ->
      assert_bool "positions differ" (positions (spawn 1) <> positions (spawn 2)) );
    ( "keeps every field but pos, in order" >:: fun _ ->
      let strip (e : Entity.t) = { e with pos = Vec2d.zero } in
      assert_equal
        (List.map strip (World.entities World.default))
        (List.map strip (World.entities (spawn 3))) );
    ( "keeps the walls" >:: fun _ ->
      assert_equal (World.walls World.default) (World.walls (spawn 3)) );
    ( "nobody spawns in a wall" >:: fun _ ->
      for_all_spawns (fun seed w ->
          List.iter
            (fun e ->
              List.iter
                (fun wall ->
                  assert_bool (Printf.sprintf "seed %d" seed)
                    (not (Rect.overlaps wall (Entity.hitbox e))))
                (World.walls w))
            (World.entities w)) );
    ( "everyone spawns inside the arena" >:: fun _ ->
      for_all_spawns (fun seed w ->
          List.iter
            (fun (e : Entity.t) ->
              assert_bool (Printf.sprintf "seed %d" seed)
                (e.pos.x >= 0. && e.pos.y >= 0.
                && e.pos.x +. e.size <= 400. && e.pos.y +. e.size <= 400.))
            (World.entities w)) );
    ( "players spawn at least min_gap apart" >:: fun _ ->
      for_all_spawns (fun seed w ->
          match World.entities w with
          | [ a; b ] ->
              assert_bool (Printf.sprintf "seed %d" seed)
                (Vec2d.dist (center a) (center b) >= 100.)
          | _ -> assert_failure "expected two entities") );
    ( "custom min_gap is respected" >:: fun _ ->
      List.iter
        (fun seed ->
          let w = Spawn.randomize ~min_gap:250. (Random.State.make [| seed |]) World.default in
          match World.entities w with
          | [ a; b ] -> assert_bool "gap" (Vec2d.dist (center a) (center b) >= 250.)
          | _ -> assert_failure "expected two entities")
        seeds );
    ( "impossible gap raises Failure" >:: fun _ ->
      match Spawn.randomize ~min_gap:10_000. (Random.State.make [| 0 |]) World.default with
      | _ -> assert_failure "expected Failure"
      | exception Failure _ -> () );
  ]

(* ---------- Trainer ---------- *)

let tally_of = List.fold_left Trainer.record Trainer.empty
let assert_rate expected got =
  assert_equal ~cmp:feq ~printer:string_of_float expected got

let trainer_tests =
  let greedy = (module Greedy_strategy : Strategy.S)
  and stay = (module Strategy.Stay : Strategy.S) in
  let hunter = mk ~id:1 ~role:Entity.Hunter ~speed:100. 200. 0. in
  [
    ( "dt is 20 steps per second" >:: fun _ -> assert_rate 0.05 Trainer.dt );
    ( "hunter catches a hider that stays" >:: fun _ ->
      let w = World.init ~walls:[] ~entities:[ mk 0. 0.; hunter ] in
      let o, secs = Trainer.play (Game.init ~time_limit:20. w [ stay; greedy ]) in
      assert_outcome Game.Hunters_win o;
      (* 200 px at 100 px/s, minus the 10 px the boxes need to touch *)
      assert_bool "about 1.9 s" (secs > 1.8 && secs < 2.0) );
    ( "hider walled off survives the whole time" >:: fun _ ->
      let wall = Rect.{ pos = Vec2d.{ x = 100.; y = -1000. }; w = 10.; h = 2000. } in
      let w = World.init ~walls:[ wall ] ~entities:[ mk 0. 0.; hunter ] in
      let o, secs = Trainer.play (Game.init ~time_limit:3. w [ stay; greedy ]) in
      assert_outcome Game.Hiders_win o;
      assert_rate 3. secs );
    ( "empty tally has no rounds" >:: fun _ ->
      assert_equal 0 (Trainer.rounds Trainer.empty);
      assert_rate 0. (Trainer.hider_rate Trainer.empty);
      assert_rate 0. (Trainer.hunter_rate Trainer.empty) );
    ( "tally counts each side" >:: fun _ ->
      let t = tally_of Game.[ Hiders_win; Hunters_win; Hiders_win; Hiders_win ] in
      assert_equal ~printer:string_of_int 4 (Trainer.rounds t);
      assert_equal ~printer:string_of_int 3 (Trainer.hider_wins t);
      assert_equal ~printer:string_of_int 1 (Trainer.hunter_wins t);
      assert_rate 0.75 (Trainer.hider_rate t);
      assert_rate 0.25 (Trainer.hunter_rate t) );
    ( "record rejects Ongoing" >:: fun _ ->
      assert_raises (Invalid_argument "Trainer.record: game is still ongoing")
        (fun () -> Trainer.record Trainer.empty Game.Ongoing) );
  ]

(* ---------- Greedy_strategy ---------- *)

(* directions may have any length, so compare them normalized *)
let assert_dir ~x ~y d =
  let want = Vec2d.normalize (v x y) in
  assert_vec ~x:want.x ~y:want.y (Vec2d.normalize d)

(* [greedy_test name entities ~x ~y]: the first entity in [entities] decides
   on a direction parallel to (x, y) *)
let greedy_test name entities ~x ~y =
  name >:: fun _ ->
  let w = World.init ~walls:[] ~entities in
  let a = Greedy_strategy.decide w (List.hd entities) in
  assert_bool "greedy never grabs" (not a.grab);
  assert_dir ~x ~y a.dir

let hunter_at ?(id = 1) ?size x y = mk ~id ~role:Entity.Hunter ?size x y
let hider_at ?(id = 0) ?size x y = mk ~id ?size x y
let dead (e : Entity.t) = { e with alive = false }

let greedy_strategy_tests =
  [
    greedy_test "hunter heads for the hider" [ hunter_at 0. 0.; hider_at 30. 40. ] ~x:3. ~y:4.;
    greedy_test "hunter picks the closest hider"
      [ hunter_at 0. 0.; hider_at ~id:0 100. 0.; hider_at ~id:2 0. (-50.) ] ~x:0. ~y:(-1.);
    greedy_test "hunter ignores dead hiders"
      [ hunter_at 0. 0.; dead (hider_at ~id:0 10. 0.); hider_at ~id:2 0. 100. ] ~x:0. ~y:1.;
    greedy_test "hunter ignores other hunters"
      [ hunter_at 0. 0.; hunter_at ~id:2 10. 0.; hider_at 0. 100. ] ~x:0. ~y:1.;
    greedy_test "hider runs straight away" [ hider_at 0. 0.; hunter_at 30. 40. ] ~x:(-3.) ~y:(-4.);
    greedy_test "hider flees the closest hunter"
      [ hider_at 0. 0.; hunter_at ~id:1 100. 0.; hunter_at ~id:2 0. 50. ] ~x:0. ~y:(-1.);
    greedy_test "hider ignores dead hunters"
      [ hider_at 0. 0.; dead (hunter_at ~id:1 10. 0.); hunter_at ~id:2 0. 100. ] ~x:0. ~y:(-1.);
    greedy_test "hider ignores other hiders"
      [ hider_at 0. 0.; hider_at ~id:2 10. 0.; hunter_at 0. 100. ] ~x:0. ~y:(-1.);
    greedy_test "tie goes to the first in order"
      [ hunter_at 0. 0.; hider_at ~id:0 50. 0.; hider_at ~id:2 0. 50. ] ~x:1. ~y:0.;
    (* hunter center (5, 5), hider center (15, 35); top-left corners would give (0, 20) *)
    greedy_test "measures between centers"
      [ hunter_at ~size:10. 0. 0.; hider_at ~size:30. 0. 20. ] ~x:10. ~y:30.;
    greedy_test "hunter with no living hider stays"
      [ hunter_at 0. 0.; dead (hider_at 10. 0.) ] ~x:0. ~y:0.;
    greedy_test "hider with no hunters stays" [ hider_at 0. 0. ] ~x:0. ~y:0.;
    greedy_test "same center as target stays" [ hunter_at 5. 5.; hider_at 5. 5. ] ~x:0. ~y:0.;
  ]

(* ---------- User_input_strategy ---------- *)

(* [keys_test name held ~x ~y]: holding exactly the keys [held] gives (x, y) *)
let keys_test name held ~x ~y =
  name >:: fun _ ->
  let dir = User_input_strategy.direction_of_keys (fun k -> List.mem k held) in
  assert_equal ~cmp:feq ~printer:string_of_float ~msg:"x" x dir.x;
  assert_equal ~cmp:feq ~printer:string_of_float ~msg:"y" y dir.y

let user_input_strategy_tests =
  Raylib.Key.
    [
      keys_test "no keys" [] ~x:0. ~y:0.;
      keys_test "W is up" [ W ] ~x:0. ~y:(-1.);
      keys_test "A is left" [ A ] ~x:(-1.) ~y:0.;
      keys_test "S is down" [ S ] ~x:0. ~y:1.;
      keys_test "D is right" [ D ] ~x:1. ~y:0.;
      keys_test "W+D is up-right" [ W; D ] ~x:1. ~y:(-1.);
      keys_test "A+D cancel" [ A; D ] ~x:0. ~y:0.;
      keys_test "all four cancel" [ W; A; S; D ] ~x:0. ~y:0.;
      keys_test "Up is up" [ Up ] ~x:0. ~y:(-1.);
      keys_test "Left is left" [ Left ] ~x:(-1.) ~y:0.;
      keys_test "Down is down" [ Down ] ~x:0. ~y:1.;
      keys_test "Right is right" [ Right ] ~x:1. ~y:0.;
      keys_test "arrow and letter mix" [ W; Right ] ~x:1. ~y:(-1.);
      keys_test "other keys ignored" [ Q; Space ] ~x:0. ~y:0.;
    ]

(* ---------- Mlp ---------- *)

(* 2 -> 2 -> 1 with identity first layer and summing output layer, bias 0.5 *)
let small_mlp () =
  Mlp.with_params
    (Mlp.init (Random.State.make [| 0 |]) [ 2; 2; 1 ])
    [ [| 1.; 0.; 0.; 1. |]; [| 0.; 0. |]; [| 1.; 1. |]; [| 0.5 |] ]

(* writes [n] to a temp file and reads it back *)
let round_trip n =
  let file = Filename.temp_file "mlp" ".txt" in
  let oc = open_out file in
  Mlp.write oc n;
  close_out oc;
  let ic = Scanf.Scanning.open_in file in
  let n' = Mlp.read ic in
  Scanf.Scanning.close_in ic;
  Sys.remove file;
  n'

let float_array_printer a =
  "[" ^ String.concat "; " (Array.to_list (Array.map string_of_float a)) ^ "]"

let mlp_tests =
  [
    ( "init keeps sizes" >:: fun _ ->
      assert_equal [ 4; 5; 5; 2 ]
        (Mlp.sizes (Mlp.init (Random.State.make [| 1 |]) [ 4; 5; 5; 2 ])) );
    ( "forward output length" >:: fun _ ->
      let n = Mlp.init (Random.State.make [| 1 |]) [ 4; 5; 5; 2 ] in
      assert_equal 2 (Array.length (Mlp.forward n [| 0.1; 0.2; 0.3; 0.4 |])) );
    ( "forward: tanh hidden, linear output" >:: fun _ ->
      assert_equal ~cmp:feq ~printer:string_of_float
        (tanh 1. +. tanh (-2.) +. 0.5)
        (Mlp.forward (small_mlp ()) [| 1.; -2. |]).(0) );
    ( "forward wrong input length" >:: fun _ ->
      assert_raises (Invalid_argument "Mlp.forward: input has the wrong length")
        (fun () -> Mlp.forward (small_mlp ()) [| 1. |]) );
    ( "init rejects one layer" >:: fun _ ->
      assert_raises
        (Invalid_argument "Mlp.init: need at least two positive layer widths")
        (fun () -> Mlp.init (Random.State.make [| 1 |]) [ 4 ]) );
    ( "with_params rejects a bad shape" >:: fun _ ->
      assert_raises (Invalid_argument "Mlp.with_params: shape mismatch")
        (fun () ->
          Mlp.with_params (small_mlp ())
            [ [| 1.; 1. |]; [| 0.; 0. |]; [| 1.; 1. |]; [| 0. |] ]) );
    ( "same seed, same network" >:: fun _ ->
      let mk () = Mlp.init (Random.State.make [| 7 |]) [ 4; 5; 1 ] in
      assert_equal ~printer:float_array_printer
        (Mlp.forward (mk ()) [| 1.; 2.; 3.; 4. |])
        (Mlp.forward (mk ()) [| 1.; 2.; 3.; 4. |]) );
    ( "write then read is exact" >:: fun _ ->
      let n = Mlp.init (Random.State.make [| 3 |]) [ 4; 5; 5; 2 ] in
      let n' = round_trip n in
      assert_equal [ 4; 5; 5; 2 ] (Mlp.sizes n');
      assert_equal ~printer:float_array_printer
        (Mlp.forward n [| 0.3; -0.1; 0.9; 0.5 |])
        (Mlp.forward n' [| 0.3; -0.1; 0.9; 0.5 |]) );
  ]

(* ---------- Ppo ---------- *)

let half_log_2pi = 0.5 *. log (2. *. Float.pi)

let ppo_world =
  World.init ~walls:[]
    ~entities:
      [
        mk ~id:0 ~role:Entity.Hider 30. 70.;
        mk ~id:1 ~role:Entity.Hunter 190. 390.;
      ]

let float_arrays_eq a b =
  Array.length a = Array.length b && Array.for_all2 feq a b

let assert_floats expected actual =
  assert_equal ~cmp:float_arrays_eq ~printer:float_array_printer expected actual

(* the action [ag] samples (seed 0) at a fixed obs, with the given [adv] and
   [ret] *)
let one_sample ag ~adv ~ret =
  let obs = [| 0.1; 0.2; 0.8; 0.9 |] in
  let act, logp = Ppo.act (Random.State.make [| 0 |]) ag obs in
  { Ppo.obs; act; logp; adv; ret }

(* The PyTorch backend, started once for the whole suite. [None] if it
   cannot start (no uv or no torch); the tests that need it are then
   skipped, so the rest of the suite still runs without Python. *)
let backend =
  lazy
    (try Some (Torch_backend.start ~script:"../python/ppo_torch.py" ())
     with Failure m ->
       prerr_endline ("skipping the PyTorch tests: " ^ m);
       None)

(* [torch name f] is a test that runs [f] on the backend, skipped without it *)
let torch name f =
  name >:: fun _ ->
  match Lazy.force backend with
  | Some b -> f b
  | None -> skip_if true "no PyTorch backend"

(* [n] updates of [l] on copies of [s] *)
let rec train_on b n l s =
  if n = 0 then l
  else train_on b (n - 1) (Ppo.update b (Random.State.make [| n |]) l (Array.make 8 s)) s

(* 600 fixed samples of made-up experience for agent [ag] *)
let fixed_samples ag =
  let r = Random.State.make [| 11 |] in
  let f () = Random.State.float r 1. -. 0.5 in
  Array.init 600 (fun _ ->
      let obs = Array.init 4 (fun _ -> f ()) in
      let act, logp = Ppo.act r ag obs in
      { Ppo.obs; act; logp; adv = 3. *. f (); ret = f () +. 0.5 })

let ppo_tests =
  [
    ( "log_prob at the mean, std 1" >:: fun _ ->
      assert_equal ~cmp:feq ~printer:string_of_float (-2. *. half_log_2pi)
        (Ppo.log_prob ~mean:[| 1.; 2. |] ~log_std:[| 0.; 0. |] [| 1.; 2. |]) );
    ( "log_prob one std away, std e" >:: fun _ ->
      assert_equal ~cmp:feq ~printer:string_of_float
        (-0.5 -. 1. -. half_log_2pi)
        (Ppo.log_prob ~mean:[| 0. |] ~log_std:[| 1. |] [| exp 1. |]) );
    ( "gae with lambda 1 is the discounted return" >:: fun _ ->
      let adv, ret =
        Ppo.gae ~gamma:0.5 ~lambda:1. ~rewards:[| 1.; 2.; 4. |]
          ~values:[| 1.; 1.; 1. |] ()
      in
      (* returns: 4, then 2 + 0.5*4 = 4, then 1 + 0.5*4 = 3 *)
      assert_floats [| 3.; 4.; 4. |] ret;
      assert_floats [| 2.; 3.; 3. |] adv );
    ( "gae with lambda 0 is one-step TD" >:: fun _ ->
      let adv, ret =
        Ppo.gae ~gamma:0.5 ~lambda:0. ~rewards:[| 1.; 2. |] ~values:[| 2.; 4. |] ()
      in
      (* delta_0 = 1 + 0.5*4 - 2, delta_1 = 2 + 0 - 4 *)
      assert_floats [| 1.; -2. |] adv;
      assert_floats [| 3.; 2. |] ret );
    ( "gamma halves the weight over one halflife" >:: fun _ ->
      assert_equal ~cmp:feq ~printer:string_of_float 0.5 (Ppo.gamma ~dt:Ppo.halflife) );
    ( "gamma does not depend on the step size" >:: fun _ ->
      (* 3 s ahead counts the same at 20 or 1000 steps per second *)
      assert_equal ~cmp:feq ~printer:string_of_float
        (Ppo.gamma ~dt:0.05 ** 60.)
        (Ppo.gamma ~dt:0.001 ** 3000.) );
    ( "lambda halves the weight over its halflife" >:: fun _ ->
      assert_equal ~cmp:feq ~printer:string_of_float 0.5
        (Ppo.lambda ~dt:Ppo.lambda_halflife) );
    ( "lambda does not depend on the step size" >:: fun _ ->
      assert_equal ~cmp:feq ~printer:string_of_float
        (Ppo.lambda ~dt:0.05 ** 20.)
        (Ppo.lambda ~dt:0.001 ** 1000.) );
    ( "gae bootstraps from the value after a cut-off episode" >:: fun _ ->
      let adv, ret =
        Ppo.gae ~bootstrap:4. ~gamma:0.5 ~lambda:1. ~rewards:[| 1.; 2. |]
          ~values:[| 1.; 1. |] ()
      in
      (* returns: 2 + 0.5*4 = 4, then 1 + 0.5*4 = 3 *)
      assert_floats [| 3.; 4. |] ret;
      assert_floats [| 2.; 3. |] adv );
    ( "gae length mismatch" >:: fun _ ->
      assert_raises (Invalid_argument "Ppo.gae: length mismatch") (fun () ->
          Ppo.gae ~gamma:0.9 ~lambda:0.9 ~rewards:[| 1. |] ~values:[||] ()) );
    ( "observe: own center then opponent center, from the middle, scaled" >:: fun _ ->
      let hider = List.hd (World.entities ppo_world) in
      assert_floats [| -165. /. 400.; -125. /. 400.; -5. /. 400.; 195. /. 400. |]
        (Ppo.observe ppo_world hider) );
    ( "observe: no living opponent uses own center" >:: fun _ ->
      let hider = List.hd (World.entities ppo_world) in
      let w =
        World.with_entities ppo_world
          (List.map
             (fun (e : Entity.t) -> if e.role = Hunter then { e with alive = false } else e)
             (World.entities ppo_world))
      in
      assert_floats [| -165. /. 400.; -125. /. 400.; -165. /. 400.; -125. /. 400. |]
        (Ppo.observe w hider) );
    ( "act is reproducible from the seed" >:: fun _ ->
      let ag = Ppo.init (Random.State.make [| 4 |]) in
      let o = [| 0.1; 0.2; 0.3; 0.4 |] in
      let a1, l1 = Ppo.act (Random.State.make [| 9 |]) ag o in
      let a2, l2 = Ppo.act (Random.State.make [| 9 |]) ag o in
      assert_floats a1 a2;
      assert_equal ~cmp:feq l1 l2 );
    torch "update moves value toward the return" (fun b ->
      let ag = Ppo.init (Random.State.make [| 5 |]) in
      let s = one_sample ag ~adv:1. ~ret:3. in
      let before = Float.abs (Ppo.value ag s.obs -. 3.) in
      let ag' = Ppo.agent (train_on b 30 (Ppo.learner ag) s) in
      let after = Float.abs (Ppo.value ag' s.obs -. 3.) in
      assert_bool (Printf.sprintf "%f -> %f" before after) (after < before) );
    torch "update makes a good action more likely" (fun b ->
      let ag = Ppo.init (Random.State.make [| 5 |]) in
      let s = one_sample ag ~adv:1. ~ret:0. in
      (* a lone sample normalizes to advantage 0, so mix in a bad action *)
      let bad = { s with act = Array.map (fun x -> -.x) s.act; adv = -1. } in
      let bad = { bad with logp = Ppo.action_log_prob ag bad.obs bad.act } in
      let l =
        List.fold_left
          (fun l i -> Ppo.update b (Random.State.make [| i |]) l [| s; bad; s; bad |])
          (Ppo.learner ag) (List.init 30 Fun.id)
      in
      let before = Ppo.action_log_prob ag s.obs s.act in
      let after = Ppo.action_log_prob (Ppo.agent l) s.obs s.act in
      assert_bool (Printf.sprintf "%f -> %f" before after) (after > before) );
    ( "action_log_prob matches act" >:: fun _ ->
      let ag = Ppo.init (Random.State.make [| 8 |]) in
      let o = [| 0.4; 0.4; 0.6; 0.1 |] in
      let a, l = Ppo.act (Random.State.make [| 3 |]) ag o in
      assert_equal ~cmp:feq ~printer:string_of_float l (Ppo.action_log_prob ag o a) );
    ( "losses: value is the mean squared error" >:: fun _ ->
      let ag = Ppo.init (Random.State.make [| 5 |]) in
      let s = one_sample ag ~adv:1. ~ret:3. in
      let s2 = { (one_sample ag ~adv:(-1.) ~ret:(-2.)) with obs = [| 0.7; 0.1; 0.3; 0.5 |] } in
      let s2 = { s2 with logp = Ppo.action_log_prob ag s2.obs s2.act } in
      let sq (x : Ppo.sample) = (Ppo.value ag x.obs -. x.ret) ** 2. in
      let _, v = Ppo.losses (Ppo.learner ag) [| s; s2 |] in
      assert_equal ~cmp:feq ~printer:string_of_float ((sq s +. sq s2) /. 2.) v );
    ( "losses: policy is 0 before any update" >:: fun _ ->
      (* ratio 1 everywhere, so the loss is minus the mean normalized
         advantage, which is 0 *)
      let ag = Ppo.init (Random.State.make [| 5 |]) in
      let s = one_sample ag ~adv:1. ~ret:0. in
      let bad = { s with act = Array.map (fun x -> -.x) s.act; adv = -1. } in
      let bad = { bad with logp = Ppo.action_log_prob ag bad.obs bad.act } in
      let p, _ = Ppo.losses (Ppo.learner ag) [| s; bad |] in
      assert_equal ~cmp:feq ~printer:string_of_float 0. p );
    ( "flip_obs mirrors both positions" >:: fun _ ->
      assert_floats [| -0.1; 0.2; -0.3; 0.4 |] (Ppo.flip_obs (-1., 1.) [| 0.1; 0.2; 0.3; 0.4 |]);
      assert_floats [| 0.1; -0.2; 0.3; -0.4 |] (Ppo.flip_obs (1., -1.) [| 0.1; 0.2; 0.3; 0.4 |]) );
    ( "flip_act mirrors the move" >:: fun _ ->
      assert_floats [| -1.; -2. |] (Ppo.flip_act (-1., -1.) [| 1.; 2. |]) );
    ( "flips are the three mirrorings" >:: fun _ ->
      assert_equal [ (-1., 1.); (1., -1.); (-1., -1.) ] Ppo.flips );
    ( "observe of a mirrored world is the mirrored observation" >:: fun _ ->
      (* mirror ppo_world left-right: x -> 400 - x - size *)
      let mirror (e : Entity.t) = { e with pos = { e.pos with x = 400. -. e.pos.x -. e.size } } in
      let w = World.with_entities ppo_world (List.map mirror (World.entities ppo_world)) in
      let hider w = List.hd (World.entities w) in
      assert_floats
        (Ppo.flip_obs (-1., 1.) (Ppo.observe ppo_world (hider ppo_world)))
        (Ppo.observe w (hider w)) );
    ( "symmetry_loss is the mean squared asymmetry" >:: fun _ ->
      let ag = Ppo.init (Random.State.make [| 5 |]) in
      let s = one_sample ag ~adv:1. ~ret:3. in
      let s2 = { s with obs = [| 0.3; -0.1; -0.2; 0.4 |] } in
      let mean_of xs = List.fold_left ( +. ) 0. xs /. float (List.length xs) in
      let each f = mean_of (List.concat_map (fun g -> List.concat_map (f g) [ s; s2 ]) Ppo.flips) in
      let value =
        each (fun g (x : Ppo.sample) ->
            [ (Ppo.value ag (Ppo.flip_obs g x.obs) -. Ppo.value ag x.obs) ** 2. ])
      in
      let policy =
        each (fun g (x : Ppo.sample) ->
            let a = Ppo.mean ag (Ppo.flip_obs g x.obs)
            and b = Ppo.flip_act g (Ppo.mean ag x.obs) in
            [ (a.(0) -. b.(0)) ** 2.; (a.(1) -. b.(1)) ** 2. ])
      in
      let p, v = Ppo.symmetry_loss (Ppo.learner ag) [| s; s2 |] in
      assert_equal ~cmp:feq ~printer:string_of_float policy p;
      assert_equal ~cmp:feq ~printer:string_of_float value v );
    ( "symmetry_loss of an empty batch is nan" >:: fun _ ->
      let p, v = Ppo.symmetry_loss (Ppo.learner (Ppo.init (Random.State.make [| 5 |]))) [||] in
      assert_bool "nan" (Float.is_nan p && Float.is_nan v) );
    torch "update makes the networks more symmetric" (fun b ->
      let ag = Ppo.init (Random.State.make [| 5 |]) in
      let s = one_sample ag ~adv:1. ~ret:3. in
      let batch = [| s |] in
      let p0, v0 = Ppo.symmetry_loss (Ppo.learner ag) batch in
      let p1, v1 = Ppo.symmetry_loss (train_on b 30 (Ppo.learner ag) s) batch in
      assert_bool (Printf.sprintf "policy %f -> %f" p0 p1) (p1 < p0);
      assert_bool (Printf.sprintf "value %f -> %f" v0 v1) (v1 < v0) );
    ( "losses of an empty batch are nan" >:: fun _ ->
      let p, v = Ppo.losses (Ppo.learner (Ppo.init (Random.State.make [| 5 |]))) [||] in
      assert_bool "nan" (Float.is_nan p && Float.is_nan v) );
    torch "update with an empty batch changes nothing" (fun b ->
      let ag = Ppo.init (Random.State.make [| 5 |]) in
      let ag' = Ppo.agent (Ppo.update b (Random.State.make [| 1 |]) (Ppo.learner ag) [||]) in
      let o = [| 0.5; 0.5; 0.1; 0.1 |] in
      assert_equal ~cmp:feq (Ppo.value ag o) (Ppo.value ag' o) );
    torch "PyTorch losses match the OCaml ones" (fun b ->
      let ag = Ppo.init (Random.State.make [| 5 |]) in
      let s = fixed_samples ag in
      (* move away from the data-collecting policy so the ratio is not 1 *)
      let l = Ppo.update b (Random.State.make [| 3 |]) (Ppo.learner ag) s in
      let (p, v), (sp, sv) = Ppo.torch_losses b l s in
      let p', v' = Ppo.losses l s and sp', sv' = Ppo.symmetry_loss l s in
      List.iter
        (fun (name, want, got) ->
          assert_equal ~msg:name ~cmp:feq ~printer:string_of_float want got)
        [ ("policy", p', p); ("value", v', v); ("policy asym", sp', sp); ("value asym", sv', sv) ] );
    torch "two updates match the old owl-base implementation" (fun b ->
      (* the numbers the owl-base version of Ppo.update gave on this run,
         before issue #41 moved training to PyTorch *)
      let ag = Ppo.init (Random.State.make [| 5 |]) in
      let s = fixed_samples ag in
      let rng = Random.State.make [| 3 |] in
      let l = Ppo.update b rng (Ppo.learner ag) s in
      let l = Ppo.update b rng l s in
      let p, v = Ppo.losses l s and sp, sv = Ppo.symmetry_loss l s in
      let close want got = Float.abs (want -. got) < 1e-9 in
      List.iter
        (fun (name, want, got) ->
          assert_equal ~msg:name ~cmp:close ~printer:(Printf.sprintf "%.12g") want got)
        [
          ("policy", -0.00762864351856, p);
          ("value", 0.0994547485546, v);
          ("policy asym", 0.000195269993879, sp);
          ("value asym", 0.00101067121775, sv);
        ] );
    ( "write then read is exact" >:: fun _ ->
      let ag = Ppo.init (Random.State.make [| 6 |]) in
      let file = Filename.temp_file "ppo" ".txt" in
      let oc = open_out file in
      Ppo.write oc ag;
      close_out oc;
      let ic = Scanf.Scanning.open_in file in
      let ag' = Ppo.read ic in
      Scanf.Scanning.close_in ic;
      Sys.remove file;
      let o = [| 0.3; 0.6; 0.2; 0.9 |] in
      assert_equal ~cmp:feq (Ppo.value ag o) (Ppo.value ag' o);
      let a, l = Ppo.act (Random.State.make [| 2 |]) ag o in
      let a', l' = Ppo.act (Random.State.make [| 2 |]) ag' o in
      assert_floats a a';
      assert_equal ~cmp:feq l l' );
  ]

(* ---------- Trainer PPO rounds ---------- *)

let ppo_round ?(time_limit = 2.) ?jitter ~hider ~hunter () =
  let ag seed = Some (Ppo.init (Random.State.make [| seed |])) in
  Trainer.play_ppo ?jitter (Random.State.make [| 0 |]) ~time_limit
    ~hider:(if hider then ag 1 else None)
    ~hunter:(if hunter then ag 2 else None)
    World.default

(* [World.default] with its hider's top-left corner at [hider] and its
   hunter's at [hunter] *)
let shield_world (hx, hy) (ux, uy) =
  World.with_entities World.default
    (List.map
       (fun (e : Entity.t) ->
         match e.role with
         | Hider -> { e with pos = Vec2d.{ x = hx; y = hy } }
         | Hunter -> { e with pos = Vec2d.{ x = ux; y = uy } })
       (World.entities World.default))

(* a round where the greedy hunter catches a PPO hider: the returns
   recomputed from the rewards (survival, minus the jitter penalty if
   [jitter]) next to the ones [play_ppo] gave, and the last of them *)
let caught_returns ?jitter () =
  let o, _, ex = ppo_round ~time_limit:60. ?jitter ~hider:true ~hunter:false () in
  assert_equal ~printer:(fun o -> if o = Game.Hunters_win then "caught" else "not caught")
    Game.Hunters_win o;
  let n = Array.length ex.hider in
  let g = Ppo.gamma ~dt:Trainer.dt and l = Ppo.lambda ~dt:Trainer.dt in
  (* the catching step earns no survival, the n - 1 before it 1 - gamma
     each; with lambda < 1 returns mix in the value network, so recompute *)
  let rewards =
    Array.init n (fun i ->
        let survival = if i < n - 1 then 1. -. g else 0. in
        let penalty =
          match jitter with
          | Some coef when i >= 2 ->
              Trainer.jitter_penalty ~coef ~older:ex.hider.(i - 2).act
                ~previous:ex.hider.(i - 1).act ~current:ex.hider.(i).act ()
          | _ -> 0.
        in
        survival -. penalty)
  in
  let _, ret =
    Ppo.gae ~gamma:g ~lambda:l ~rewards
      ~values:(Array.map (fun (s : Ppo.sample) -> s.ret -. s.adv) ex.hider) ()
  in
  let got = Array.map (fun (s : Ppo.sample) -> s.ret) ex.hider in
  ([| ret; got |], got.(n - 1))

let check ~h ~u ~out ~input () =
  Trainer.check_files ~hider_ppo:h ~hunter_ppo:u ~out ~input

let trainer_ppo_tests =
  [
    ( "survival_reward is +-(1 - gamma)" >:: fun _ ->
      let r = 1. -. Ppo.gamma ~dt:Trainer.dt in
      assert_equal ~cmp:feq ~printer:string_of_float r
        (Trainer.survival_reward Entity.Hider);
      assert_equal ~cmp:feq ~printer:string_of_float (-.r)
        (Trainer.survival_reward Entity.Hunter) );
    ( "play_ppo caught hider: return is 1 - gamma^steps survived" >:: fun _ ->
      let ret, last = caught_returns () in
      assert_floats ret.(0) ret.(1);
      assert_equal ~cmp:feq ~printer:string_of_float 0. last );
    ( "play_ppo caught hider with jitter on: returns include the penalty" >:: fun _ ->
      let ret, last = caught_returns ~jitter:Trainer.jitter_coef () in
      assert_floats ret.(0) ret.(1);
      assert_bool "the last step was penalized" (last <= 0.) );
    ( "play_ppo time-out: last return bootstraps from the value" >:: fun _ ->
      let o, _, ex = ppo_round ~time_limit:0.5 ~hider:true ~hunter:false () in
      assert_equal Game.Hiders_win o;
      let last = ex.hider.(Array.length ex.hider - 1) in
      (* without bootstrapping it would be exactly the step's 1 - gamma *)
      assert_bool "bootstrapped"
        (Float.abs (last.ret -. (1. -. Ppo.gamma ~dt:Trainer.dt)) > 1e-6) );
    ( "play_ppo both ppo: one sample per step each" >:: fun _ ->
      let o, secs, ex = ppo_round ~hider:true ~hunter:true () in
      assert_bool "finished" (o <> Game.Ongoing);
      let steps = int_of_float (Float.round (secs /. Trainer.dt)) in
      assert_equal ~printer:string_of_int steps (Array.length ex.hunter);
      assert_equal ~printer:string_of_int steps (Array.length ex.hider) );
    ( "play_ppo greedy hunter has no samples" >:: fun _ ->
      let _, _, ex = ppo_round ~hider:true ~hunter:false () in
      assert_equal 0 (Array.length ex.hunter);
      assert_bool "hider has samples" (Array.length ex.hider > 0) );
    ( "play_ppo greedy hider has no samples" >:: fun _ ->
      let _, _, ex = ppo_round ~hider:false ~hunter:true () in
      assert_equal 0 (Array.length ex.hider);
      assert_bool "hunter has samples" (Array.length ex.hunter > 0) );
    ( "play_ppo is reproducible" >:: fun _ ->
      let o1, s1, e1 = ppo_round ~hider:true ~hunter:true () in
      let o2, s2, e2 = ppo_round ~hider:true ~hunter:true () in
      assert_equal o1 o2;
      assert_equal ~cmp:feq s1 s2;
      assert_floats
        (Array.map (fun (s : Ppo.sample) -> s.ret) e1.hider)
        (Array.map (fun (s : Ppo.sample) -> s.ret) e2.hider) );
    (* World.default's top-left block covers x and y 85-115; size-20
       players at these corners have centers 10 further on *)
    ( "shielded: block on the line between them" >:: fun _ ->
      assert_bool "shielded" (Trainer.shielded (shield_world (90., 30.) (90., 150.))) );
    ( "shielded: clear line" >:: fun _ ->
      assert_bool "not shielded"
        (not (Trainer.shielded (shield_world (90., 30.) (150., 30.)))) );
    ( "shielded: line only touching a block's edge" >:: fun _ ->
      (* centers at x = 115, the block's right edge *)
      assert_bool "not shielded"
        (not (Trainer.shielded (shield_world (105., 30.) (105., 150.)))) );
    ( "shielded: a carried block counts" >:: fun _ ->
      let w = shield_world (90., 30.) (90., 150.) in
      let w = World.with_carrying w [ { hider = 0; block = 0 } ] in
      assert_bool "shielded" (Trainer.shielded w) );
    ( "shielded: dead hider is not" >:: fun _ ->
      let w = shield_world (90., 30.) (90., 150.) in
      let w =
        World.with_entities w
          (List.map
             (fun (e : Entity.t) -> if e.role = Hider then { e with alive = false } else e)
             (World.entities w))
      in
      assert_bool "not shielded" (not (Trainer.shielded w)) );
    ( "play_ppo shield bonus raises the hider's returns, same moves" >:: fun _ ->
      let w = shield_world (90., 30.) (90., 150.) in
      let round shield =
        Trainer.play_ppo ~shield (Random.State.make [| 0 |]) ~time_limit:1.
          ~hider:(Some (Ppo.init ~version:V2 ~grab:true (Random.State.make [| 1 |])))
          ~hunter:None w
      in
      let _, s0, e0 = round 0. and _, s1, e1 = round 1. in
      assert_equal ~cmp:feq s0 s1;
      assert_floats
        (Array.map (fun (s : Ppo.sample) -> s.obs.(0)) e0.hider)
        (Array.map (fun (s : Ppo.sample) -> s.obs.(0)) e1.hider);
      assert_bool "first return higher with the bonus" (e1.hider.(0).ret > e0.hider.(0).ret +. 1e-6)
    );
    ( "play_ppo calls on_step once per step" >:: fun _ ->
      let calls = ref 0 and last = ref Game.Ongoing in
      let o, _, _ =
        Trainer.play_ppo
          ~on_step:(fun _ o -> incr calls; last := o)
          (Random.State.make [| 0 |]) ~time_limit:1. ~hider:None ~hunter:None
          World.default
      in
      assert_bool "called" (!calls > 0);
      assert_equal o !last );
    ( "play_ppo rejects two hiders" >:: fun _ ->
      let w =
        World.init ~walls:[]
          ~entities:[ mk ~role:Entity.Hider 0. 0.; mk ~id:1 ~role:Entity.Hider 50. 50. ]
      in
      assert_raises
        (Invalid_argument "Trainer.play_ppo: need exactly one hider and one hunter")
        (fun () ->
          Trainer.play_ppo (Random.State.make [| 0 |]) ~time_limit:1. ~hider:None
            ~hunter:None w) );
    ( "check_files: neither ppo with --out" >:: fun _ ->
      assert_raises
        (Invalid_argument "--out and --in need --hider=ppo or --hunter=ppo")
        (check ~h:false ~u:false ~out:(Some "f") ~input:None) );
    ( "check_files: neither ppo with --in" >:: fun _ ->
      assert_raises
        (Invalid_argument "--out and --in need --hider=ppo or --hunter=ppo")
        (check ~h:false ~u:false ~out:None ~input:(Some "f")) );
    ( "check_files: neither ppo, no files is fine" >:: fun _ ->
      check ~h:false ~u:false ~out:None ~input:None () );
    ( "check_files: one ppo side with files is fine" >:: fun _ ->
      check ~h:false ~u:true ~out:(Some "f") ~input:(Some "g") () );
  ]

(* ---------- Weights ---------- *)

let with_temp f =
  let file = Filename.temp_file "weights" ".txt" in
  Fun.protect ~finally:(fun () -> Sys.remove file) (fun () -> f file)

let same_agent a b =
  let o = [| 0.2; 0.7; 0.5; 0.1 |] in
  feq (Ppo.value a o) (Ppo.value b o)
  && feq (Ppo.action_log_prob a o [| 0.3; -0.4 |]) (Ppo.action_log_prob b o [| 0.3; -0.4 |])

let weights_tests =
  [
    ( "save then load, both sides" >:: fun _ ->
      with_temp (fun file ->
          let h = Ppo.init (Random.State.make [| 1 |])
          and u = Ppo.init (Random.State.make [| 2 |]) in
          Weights.save file { seed = 42; repeat = 1; hider = Some h; hunter = Some u };
          let w = Weights.load file in
          assert_equal ~printer:string_of_int 42 w.seed;
          assert_bool "hider" (same_agent h (Option.get w.hider));
          assert_bool "hunter" (same_agent u (Option.get w.hunter))) );
    ( "save then load, hunter only" >:: fun _ ->
      with_temp (fun file ->
          let u = Ppo.init (Random.State.make [| 2 |]) in
          Weights.save file { seed = 7; repeat = 1; hider = None; hunter = Some u };
          let w = Weights.load file in
          assert_equal 7 w.seed;
          assert_bool "no hider" (w.hider = None);
          assert_bool "hunter" (same_agent u (Option.get w.hunter))) );
    ( "load rejects junk" >:: fun _ ->
      with_temp (fun file ->
          let oc = open_out file in
          output_string oc "hello\n";
          close_out oc;
          match Weights.load file with
          | _ -> assert_failure "loaded junk"
          | exception Failure _ -> ()) );
    ( "load rejects a cut-off file" >:: fun _ ->
      with_temp (fun file ->
          let oc = open_out file in
          output_string oc "seed 3\nhider\nmlp 4 4 5 5 2\n 0x1p+0";
          close_out oc;
          match Weights.load file with
          | _ -> assert_failure "loaded a cut-off file"
          | exception Failure _ -> ()) );
  ]

let jitter_tests =
  let right = [| 1.; 0. |] in
  let left = [| -1.; 0. |] in
  let up = [| 0.; -1. |] in
  let penalty older previous current =
    Trainer.jitter_penalty ~older ~previous ~current ()
  in
  let maximum = 0.05 *. (1. -. Ppo.gamma ~dt:Trainer.dt) in
  [
    ( "consistent direction" >:: fun _ ->
      assert_equal ~cmp:feq 0. (penalty right right right) );
    ( "single turn" >:: fun _ ->
      assert_equal ~cmp:feq 0. (penalty right right up) );
    ( "stable after turning" >:: fun _ ->
      assert_equal ~cmp:feq 0. (penalty right up up) );
    ( "repeated turns" >:: fun _ ->
      let p = penalty right up left in
      assert_bool "positive penalty" (p > 0.);
      assert_bool "below maximum" (p < maximum) );
    ( "repeated reversals" >:: fun _ ->
      assert_equal ~cmp:feq maximum (penalty right left right) );
    ( "same direction different magnitudes" >:: fun _ ->
      assert_equal ~cmp:feq 0.
        (penalty right [| 2.; 0. |] [| 3.; 0. |]) );
  ]

let speed_tests =
  let check name f x want =
    name >:: fun _ -> assert_equal ~printer:string_of_float want (f x)
  in
  [
    check "faster 1x is 5x" Trainer.faster 1. 5.;
    check "faster 5x is 20x" Trainer.faster 5. 20.;
    check "faster 20x is inf" Trainer.faster 20. infinity;
    check "faster inf stays inf" Trainer.faster infinity infinity;
    check "faster 3x is 5x" Trainer.faster 3. 5.;
    check "faster 0.5x is 1x" Trainer.faster 0.5 1.;
    check "slower inf is 20x" Trainer.slower infinity 20.;
    check "slower 20x is 5x" Trainer.slower 20. 5.;
    check "slower 5x is 1x" Trainer.slower 5. 1.;
    check "slower 1x stays 1x" Trainer.slower 1. 1.;
    check "slower 50x is 20x" Trainer.slower 50. 20.;
    check "slower 0.5x stays 0.5x" Trainer.slower 0.5 0.5;
  ]

(* ---------- Physics.shift (several parts, whole path) ---------- *)

let r x y w h = Rect.{ pos = v x y; w; h }

let assert_shift ~x ~y got = assert_vec ~x ~y got

let shift_tests =
  [
    ( "one part, no obstacles: the whole move" >:: fun _ ->
      assert_shift ~x:10. ~y:(-4.) (Physics.shift [ (r 0. 0. 10. 10., []) ] (v 10. (-4.))) );
    ( "the shape stops when its second part hits" >:: fun _ ->
      (* body 0..10, carried block 12..22, wall from 25: the block stops it *)
      let wall = r 25. 0. 5. 50. in
      assert_shift ~x:3. ~y:0.
        (Physics.shift [ (r 0. 0. 10. 10., []); (r 12. 0. 10. 10., [ wall ]) ] (v 10. 0.)) );
    ( "each part only checks its own obstacles" >:: fun _ ->
      let wall = r 25. 0. 5. 50. in
      assert_shift ~x:10. ~y:0.
        (Physics.shift [ (r 0. 0. 10. 10., [ wall ]); (r 12. 0. 2. 10., []) ] (v 10. 0.)) );
    ( "a fast move cannot skip a thin wall" >:: fun _ ->
      assert_shift ~x:40. ~y:0.
        (Physics.shift [ (r 0. 0. 10. 10., [ r 50. 0. 1. 10. ]) ] (v 100. 0.)) );
    ( "an obstacle already overlapped is ignored" >:: fun _ ->
      assert_shift ~x:10. ~y:0.
        (Physics.shift [ (r 0. 0. 10. 10., [ r 5. 0. 10. 10. ]) ] (v 10. 0.)) );
    ( "slides along the other axis" >:: fun _ ->
      assert_shift ~x:0. ~y:5.
        (Physics.shift [ (r 0. 0. 10. 10., [ r 10. 0. 5. 50. ]) ] (v 5. 5.)) );
    ( "displacement scales speed by factor" >:: fun _ ->
      assert_vec ~x:6. ~y:0. (Physics.displacement (mk 0. 0.) ~factor:0.6 right dt) );
  ]

(* ---------- Blocks in Game.step ---------- *)

(* a test-only strategy: move in [dir], grabbing if [grab] *)
let doing ?(grab = false) dir : (module Strategy.S) =
  (module struct
    let decide _ _ = Strategy.{ dir; grab }
  end)

let with_blocks bs w = World.with_blocks w bs

(* [play w strats n] is [w] after [n] steps with [strats] *)
let play w strats n =
  let rec go g n = if n = 0 then g else go (fst (Game.step g dt)) (n - 1) in
  Game.world (go (Game.init ~time_limit:long w strats) n)

let block_x w i = (List.nth (World.blocks w) i).pos.x
let nth_entity w k = List.nth (World.entities w) k
let stay = (module Strategy.Stay : Strategy.S)

let block_tests =
  let lone ?(hunters = []) hider bs = with_blocks bs (World.init ~walls:[] ~entities:(hider :: hunters)) in
  let far_hunter = mk ~id:1 ~role:Entity.Hunter 300. 300. in
  [
    ( "grab a block within reach" >:: fun _ ->
      let w = play (lone (mk 0. 0.) [ r 12. 0. 10. 10. ]) [ doing ~grab:true Vec2d.zero ] 1 in
      assert_equal (Some 0) (World.held_block w 0) );
    ( "a block out of reach is not grabbed" >:: fun _ ->
      let w = play (lone (mk 0. 0.) [ r 20. 0. 10. 10. ]) [ doing ~grab:true Vec2d.zero ] 1 in
      assert_equal None (World.held_block w 0) );
    ( "the closest block in reach is grabbed" >:: fun _ ->
      let bs = [ r 13. 0. 10. 10.; r 0. 11. 10. 10. ] in
      let w = play (lone (mk 0. 0.) bs) [ doing ~grab:true Vec2d.zero ] 1 in
      assert_equal (Some 1) (World.held_block w 0) );
    ( "the carried block moves with the hider at carry speed" >:: fun _ ->
      let w = play (lone (mk 0. 0.) [ r 12. 0. 10. 10. ]) [ doing ~grab:true right ] 1 in
      assert_pos ~x:(10. *. Game.carry_factor) ~y:0. (nth_entity w 0);
      assert_equal ~cmp:feq ~printer:string_of_float (12. +. (10. *. Game.carry_factor)) (block_x w 0) );
    ( "letting go drops the block, which blocks the hider again" >:: fun _ ->
      let w = play (lone (mk 0. 0.) [ r 12. 0. 10. 10. ]) [ doing ~grab:true right ] 1 in
      let w = play w [ doing right ] 1 in
      assert_equal None (World.held_block w 0);
      let carried = 10. *. Game.carry_factor in
      assert_equal ~cmp:feq ~printer:string_of_float (12. +. carried) (block_x w 0);
      assert_pos ~x:(2. +. carried) ~y:0. (nth_entity w 0) );
    ( "a carried block stops the hider at a wall" >:: fun _ ->
      let w = World.init ~walls:[ r 40. (-50.) 20. 100. ] ~entities:[ mk 0. 0. ] in
      let w = play (with_blocks [ r 12. 0. 10. 10. ] w) [ doing ~grab:true right ] 5 in
      assert_equal ~cmp:feq ~printer:string_of_float 30. (block_x w 0);
      assert_pos ~x:18. ~y:0. (nth_entity w 0) );
    ( "a carried block cannot be pushed into a hunter" >:: fun _ ->
      let hunter = mk ~id:1 ~role:Entity.Hunter 25. 0. in
      let w = play (lone ~hunters:[ hunter ] (mk 0. 0.) [ r 12. 0. 10. 10. ]) [ doing ~grab:true right; stay ] 1 in
      assert_equal ~cmp:feq ~printer:string_of_float 15. (block_x w 0);
      assert_pos ~x:3. ~y:0. (nth_entity w 0) );
    ( "a hunter is stopped by a carried block, and touching it does not kill" >:: fun _ ->
      let hunter = mk ~id:1 ~role:Entity.Hunter 30. 0. in
      let w0 = lone ~hunters:[ hunter ] (mk 0. 0.) [ r 12. 0. 10. 10. ] in
      let g = Game.init ~time_limit:long w0 [ doing ~grab:true Vec2d.zero; (module Left) ] in
      let g, o = Game.step g dt in
      let g, o2 = Game.step g dt in
      let w = Game.world g in
      assert_pos ~x:22. ~y:0. (nth_entity w 1);
      assert_bool "hider alive" (nth_entity w 0).alive;
      assert_outcome Game.Ongoing o;
      assert_outcome Game.Ongoing o2 );
    ( "a free block stops a hunter too" >:: fun _ ->
      let hunter = mk ~id:1 ~role:Entity.Hunter 30. 0. in
      let w = play (lone ~hunters:[ hunter ] (mk 0. 100.) [ r 12. 0. 10. 10. ]) [ stay; (module Left) ] 1 in
      assert_pos ~x:22. ~y:0. (nth_entity w 1) );
    ( "hunters cannot grab" >:: fun _ ->
      let h = mk ~id:1 ~role:Entity.Hunter 0. 0. and hider = mk ~id:0 300. 300. in
      let w = with_blocks [ r 12. 0. 10. 10. ] (World.init ~walls:[] ~entities:[ hider; h ]) in
      let w = play w [ stay; doing ~grab:true Vec2d.zero ] 1 in
      assert_equal [] (World.carrying w) );
    ( "two hiders reach for one block: the first in order gets it" >:: fun _ ->
      let w =
        with_blocks [ r 12. 0. 10. 10. ]
          (World.init ~walls:[] ~entities:[ mk ~id:0 0. 0.; mk ~id:2 24. 0.; far_hunter ])
      in
      let w = play w [ doing ~grab:true Vec2d.zero; doing ~grab:true Vec2d.zero; stay ] 1 in
      assert_equal (Some 0) (World.carrier w 0);
      assert_equal None (World.held_block w 2) );
    ( "a caught hider drops its block" >:: fun _ ->
      let hunter = mk ~id:1 ~role:Entity.Hunter 0. 5. in
      let w = lone ~hunters:[ hunter ] (mk 0. 0.) [ r 12. 0. 10. 10. ] in
      let g = Game.init ~time_limit:long w [ doing ~grab:true Vec2d.zero; stay ] in
      let g, o = Game.step g dt in
      assert_outcome Game.Hunters_win o;
      assert_equal [] (World.carrying (Game.world g)) );
    ( "holding on keeps the same block" >:: fun _ ->
      let bs = [ r 12. 0. 10. 10.; r (-12.) 0. 10. 10. ] in
      let w = play (lone (mk 0. 0.) bs) [ doing ~grab:true right ] 3 in
      assert_equal (Some 0) (World.held_block w 0) );
  ]

(* ---------- Maps ---------- *)

let mirror_x (b : Rect.t) = r (400. -. b.pos.x -. b.w) b.pos.y b.w b.h
let mirror_y (b : Rect.t) = r b.pos.x (400. -. b.pos.y -. b.h) b.w b.h
let same_rects a b = List.sort compare a = List.sort compare b

let map_tests =
  [
    ( "classic has no blocks and the old five walls" >:: fun _ ->
      assert_equal [] (World.blocks World.classic);
      assert_equal 5 (List.length (World.walls World.classic)) );
    ( "default has four 30x30 blocks, one per quadrant" >:: fun _ ->
      let bs = World.blocks World.default in
      assert_equal 4 (List.length bs);
      List.iter (fun (b : Rect.t) -> assert_bool "30x30" (b.w = 30. && b.h = 30.)) bs;
      let quadrant (b : Rect.t) = let c = Rect.center b in (c.x < 200., c.y < 200.) in
      assert_equal 4 (List.length (List.sort_uniq compare (List.map quadrant bs))) );
    ( "default is mirror-symmetric" >:: fun _ ->
      let walls = World.walls World.default and bs = World.blocks World.default in
      assert_bool "walls left-right" (same_rects walls (List.map mirror_x walls));
      assert_bool "walls top-bottom" (same_rects walls (List.map mirror_y walls));
      assert_bool "blocks left-right" (same_rects bs (List.map mirror_x bs));
      assert_bool "blocks top-bottom" (same_rects bs (List.map mirror_y bs)) );
    ( "default: blocks touch no wall, no player, no other block" >:: fun _ ->
      let bs = World.blocks World.default in
      List.iteri
        (fun i b ->
          List.iter (fun w -> assert_bool "wall" (not (Rect.overlaps w b))) (World.walls World.default);
          List.iter
            (fun e -> assert_bool "player" (not (Rect.overlaps (Entity.hitbox e) b)))
            (World.entities World.default);
          List.iteri (fun j c -> if i <> j then assert_bool "block" (not (Rect.overlaps b c))) bs)
        bs );
    ( "default: the middle is open" >:: fun _ ->
      let mid = r 190. 190. 20. 20. in
      assert_bool "open" (List.for_all (fun w -> not (Rect.overlaps w mid)) (World.walls World.default)) );
    ( "nobody carries anything at the start" >:: fun _ ->
      assert_equal [] (World.carrying World.default) );
    ( "with_carrying rejects a missing block" >:: fun _ ->
      assert_raises (Invalid_argument "World.with_carrying: no such block") (fun () ->
          World.with_carrying World.default [ { hider = 0; block = 4 } ]) );
    ( "with_blocks clears carrying" >:: fun _ ->
      let w = World.with_carrying World.default [ { hider = 0; block = 1 } ] in
      assert_equal [] (World.carrying (World.with_blocks w (World.blocks w))) );
    ( "default world plays without errors for a while" >:: fun _ ->
      let g = Game.init ~time_limit:5. World.default [ (module Greedy_strategy); (module Greedy_strategy) ] in
      let o, _ = Trainer.play g in
      assert_bool "finished" (o <> Game.Ongoing) );
  ]

let block_spawn_tests =
  [
    ( "nobody spawns in a block" >:: fun _ ->
      for_all_spawns (fun seed w ->
          List.iter
            (fun e ->
              List.iter
                (fun b ->
                  assert_bool (Printf.sprintf "seed %d" seed) (not (Rect.overlaps b (Entity.hitbox e))))
                (World.blocks w))
            (World.entities w)) );
    ( "keeps the blocks" >:: fun _ ->
      assert_equal (World.blocks World.default) (World.blocks (spawn 3)) );
    ( "clears carrying" >:: fun _ ->
      let w = World.with_carrying World.default [ { hider = 0; block = 0 } ] in
      let w = Spawn.randomize (Random.State.make [| 1 |]) w in
      assert_equal [] (World.carrying w) );
  ]

let grab_key_tests =
  [
    ( "Space grabs" >:: fun _ ->
      assert_bool "grab" (User_input_strategy.grab_of_keys (fun k -> k = Raylib.Key.Space)) );
    ( "other keys do not grab" >:: fun _ ->
      assert_bool "no grab"
        (not (User_input_strategy.grab_of_keys (fun k -> List.mem k Raylib.Key.[ W; E; G ]))) );
  ]

let render_block_tests =
  [
    ( "render says who carries which block" >:: fun _ ->
      let w = with_blocks [ r 50. 50. 10. 10.; r 20. 0. 10. 10. ] (World.init ~walls:[] ~entities:[ mk 1. 2. ]) in
      let w = World.with_carrying w [ { hider = 0; block = 1 } ] in
      let g = Game.init ~time_limit:5. w [ stay ] in
      assert_equal ~printer:Fun.id
        "Hider 0: (1.0, 2.0) carrying block 1\nTime left: 5.0\nStatus: Ongoing"
        (Display.render g Game.Ongoing) );
  ]

(* ---------- Mlp.widen ---------- *)

let widen_tests =
  [
    ( "widen computes the same outputs, whatever the new inputs" >:: fun _ ->
      let n = Mlp.init (Random.State.make [| 1 |]) [ 4; 5; 5; 2 ] in
      let n' = Mlp.widen (Random.State.make [| 2 |]) n [ 7; 16; 16; 3 ] in
      assert_equal [ 7; 16; 16; 3 ] (Mlp.sizes n');
      let x = [| 0.3; -0.2; 0.1; 0.45 |] in
      let x' = Array.append x [| 0.9; -0.7; 1. |] in
      let y = Mlp.forward n x and y' = Mlp.forward n' x' in
      assert_floats y (Array.sub y' 0 2);
      assert_equal ~cmp:feq 0. y'.(2) );
    ( "widen rejects a smaller layer" >:: fun _ ->
      let n = Mlp.init (Random.State.make [| 1 |]) [ 4; 5; 2 ] in
      assert_raises (Invalid_argument "Mlp.widen: new widths must be as many and no smaller")
        (fun () -> Mlp.widen (Random.State.make [| 1 |]) n [ 4; 4; 2 ]) );
    ( "widen rejects a different depth" >:: fun _ ->
      let n = Mlp.init (Random.State.make [| 1 |]) [ 4; 5; 2 ] in
      assert_raises (Invalid_argument "Mlp.widen: new widths must be as many and no smaller")
        (fun () -> Mlp.widen (Random.State.make [| 1 |]) n [ 4; 5; 5; 2 ]) );
  ]

(* ---------- Ppo V2 ---------- *)

let v1_agent () = Ppo.init (Random.State.make [| 5 |])
let v2_hider () = Ppo.init ~version:Ppo.V2 ~grab:true (Random.State.make [| 5 |])
let upgraded () = Ppo.upgrade ~grab:true (Random.State.make [| 9 |]) (v1_agent ())

(* ppo_world with one block whose center is (100, 300) *)
let block_world = World.with_blocks ppo_world [ r 85. 285. 30. 30.; r 300. 300. 30. 30. ]

(* 600 samples of made-up 7-number experience for agent [ag] *)
let fixed_samples7 ag =
  let rng = Random.State.make [| 12 |] in
  let f () = Random.State.float rng 1. -. 0.5 in
  Array.init 600 (fun _ ->
      let obs = Array.init 7 (fun i -> if i = 6 then Float.round (f () +. 0.5) else f ()) in
      let act, logp = Ppo.act rng ag obs in
      { Ppo.obs; act; logp; adv = 3. *. f (); ret = f () +. 0.5 })

let ppo_v2_tests =
  [
    ( "init defaults to V1" >:: fun _ ->
      let ag = v1_agent () in
      assert_equal Ppo.V1 (Ppo.version ag);
      assert_bool "no grab" (not (Ppo.grabs ag)) );
    ( "init V2 with grab" >:: fun _ ->
      let ag = v2_hider () in
      assert_equal Ppo.V2 (Ppo.version ag);
      assert_bool "grabs" (Ppo.grabs ag);
      assert_equal 3 (Array.length (Ppo.mean ag (Array.make 7 0.1))) );
    ( "init V2 without grab has 2 outputs" >:: fun _ ->
      let ag = Ppo.init ~version:Ppo.V2 (Random.State.make [| 1 |]) in
      assert_bool "no grab" (not (Ppo.grabs ag));
      assert_equal 2 (Array.length (Ppo.mean ag (Array.make 7 0.1))) );
    ( "init rejects a V1 agent that grabs" >:: fun _ ->
      assert_raises (Invalid_argument "Ppo.init: a V1 agent cannot grab") (fun () ->
          Ppo.init ~grab:true (Random.State.make [| 1 |])) );
    ( "observe_v2: observe, then the closest block, then not holding" >:: fun _ ->
      let hider = List.hd (World.entities block_world) in
      assert_floats
        [| -165. /. 400.; -125. /. 400.; -5. /. 400.; 195. /. 400.; -100. /. 400.; 100. /. 400.; 0. |]
        (Ppo.observe_v2 block_world hider) );
    ( "observe_v2: the carried block, and holding" >:: fun _ ->
      let w = World.with_carrying block_world [ { hider = 0; block = 1 } ] in
      let hider = List.hd (World.entities w) in
      let o = Ppo.observe_v2 w hider in
      assert_floats [| 115. /. 400.; 115. /. 400.; 1. |] (Array.sub o 4 3) );
    ( "observe_v2 without blocks uses own center" >:: fun _ ->
      let hider = List.hd (World.entities ppo_world) in
      let o = Ppo.observe_v2 ppo_world hider in
      assert_floats [| o.(0); o.(1); 0. |] (Array.sub o 4 3) );
    ( "observation follows the agent's version" >:: fun _ ->
      let hider = List.hd (World.entities block_world) in
      assert_equal 4 (Array.length (Ppo.observation (v1_agent ()) block_world hider));
      assert_equal 7 (Array.length (Ppo.observation (v2_hider ()) block_world hider)) );
    ( "flip_obs of 7 numbers mirrors the block but not the flag" >:: fun _ ->
      assert_floats [| -0.1; 0.2; -0.3; 0.4; -0.5; 0.6; 1. |]
        (Ppo.flip_obs (-1., 1.) [| 0.1; 0.2; 0.3; 0.4; 0.5; 0.6; 1. |]) );
    ( "flip_act leaves the grab alone" >:: fun _ ->
      assert_floats [| 1.; -2.; 1. |] (Ppo.flip_act (1., -1.) [| 1.; 2.; 1. |]) );
    ( "observe_v2 of a mirrored world is the mirrored observation" >:: fun _ ->
      let mirror (e : Entity.t) = { e with pos = { e.pos with x = 400. -. e.pos.x -. e.size } } in
      let w = World.with_entities block_world (List.map mirror (World.entities block_world)) in
      let w = World.with_blocks w (List.map mirror_x (World.blocks block_world)) in
      let hider w = List.hd (World.entities w) in
      assert_floats
        (Ppo.flip_obs (-1., 1.) (Ppo.observe_v2 block_world (hider block_world)))
        (Ppo.observe_v2 w (hider w)) );
    ( "upgrade plays and values exactly like the V1 agent" >:: fun _ ->
      let old = v1_agent () and up = upgraded () in
      assert_equal Ppo.V2 (Ppo.version up);
      assert_bool "grabs" (Ppo.grabs up);
      List.iter
        (fun o7 ->
          let o4 = Array.sub o7 0 4 in
          let m = Ppo.mean up o7 in
          assert_floats (Ppo.mean old o4) (Array.sub m 0 2);
          let want = if o7.(6) = 1. then -2. +. Ppo.hold_bonus else -2. in
          assert_equal ~cmp:feq ~printer:string_of_float want m.(2);
          assert_equal ~cmp:feq ~printer:string_of_float (Ppo.value old o4) (Ppo.value up o7))
        [ [| 0.1; 0.2; 0.3; 0.4; 0.5; -0.5; 1. |]; [| -0.4; 0.3; 0.; 0.2; 0.1; 0.1; 0. |] ] );
    ( "upgrade resets the exploration noise to std 1" >:: fun _ ->
      (* at the mean move, the move's log density is -log(2 pi) - sum log_std *)
      let up = upgraded () and o = [| 0.1; 0.1; 0.1; 0.1; 0.1; 0.1; 0. |] in
      let m = Ppo.mean up o in
      let l = Ppo.action_log_prob up o [| m.(0); m.(1); 0. |] -. log (1. -. (1. /. (1. +. exp 2.))) in
      assert_equal ~cmp:feq ~printer:string_of_float (-.log (2. *. Float.pi)) l );
    ( "encourage_holding adds the bonus only while holding, moves unchanged" >:: fun _ ->
      let ag = Ppo.init ~version:Ppo.V2 ~grab:true (Random.State.make [| 3 |]) in
      let ag2 = Ppo.encourage_holding ~strength:2. ag in
      let o0 = [| 0.2; -0.1; 0.3; 0.05; -0.4; 0.2; 0. |] in
      let o1 = Array.append (Array.sub o0 0 6) [| 1. |] in
      let m0 = Ppo.mean ag o0 and m0' = Ppo.mean ag2 o0 in
      assert_floats m0 m0';
      let m1 = Ppo.mean ag o1 and m1' = Ppo.mean ag2 o1 in
      assert_floats (Array.sub m1 0 2) (Array.sub m1' 0 2);
      (* ag already has the default bonus on the same path; ag2 has 2 *)
      assert_equal ~cmp:feq ~printer:string_of_float (m1.(2) -. Ppo.hold_bonus +. 2.) m1'.(2) );
    ( "a fresh V2 hider keeps holding but rarely starts" >:: fun _ ->
      let ag = Ppo.init ~version:Ppo.V2 ~grab:true (Random.State.make [| 3 |]) in
      let o0 = [| 0.2; -0.1; 0.3; 0.05; -0.4; 0.2; 0. |] in
      let o1 = Array.append (Array.sub o0 0 6) [| 1. |] in
      (* other units see the holding flag too through random weights, so
         only about [hold_bonus] *)
      let jump = (Ppo.mean ag o1).(2) -. (Ppo.mean ag o0).(2) in
      assert_bool (Printf.sprintf "jump %f" jump) (Float.abs (jump -. Ppo.hold_bonus) < 0.5) );
    ( "encourage_holding rejects agents that cannot grab" >:: fun _ ->
      assert_raises (Invalid_argument "Ppo.encourage_holding: not a V2 or later agent that grabs") (fun () ->
          Ppo.encourage_holding (Ppo.init ~version:Ppo.V2 (Random.State.make [| 1 |]))) );
    ( "upgrade rejects a V2 agent" >:: fun _ ->
      assert_raises (Invalid_argument "Ppo.upgrade: agent is already at that version or newer") (fun () ->
          Ppo.upgrade (Random.State.make [| 1 |]) (v2_hider ())) );
    ( "act grabs as 0 or 1, about sigmoid of the logit often" >:: fun _ ->
      let ag = upgraded () and rng = Random.State.make [| 3 |] in
      let o = [| 0.1; 0.2; 0.3; 0.4; 0.5; -0.5; 0. |] in
      let n = 4000 in
      let grabs =
        List.init n (fun _ -> (fst (Ppo.act rng ag o)).(2))
        |> List.fold_left
             (fun acc g ->
               assert_bool "0 or 1" (g = 0. || g = 1.);
               acc +. g)
             0.
      in
      let p = grabs /. float n and want = 1. /. (1. +. exp 2.) in
      assert_bool (Printf.sprintf "%f vs %f" p want) (Float.abs (p -. want) < 0.02) );
    ( "action_log_prob matches act with a grab" >:: fun _ ->
      let ag = v2_hider () in
      let o = [| 0.4; 0.4; 0.6; 0.1; -0.2; 0.3; 1. |] in
      List.iter
        (fun seed ->
          let a, l = Ppo.act (Random.State.make [| seed |]) ag o in
          assert_equal ~cmp:feq ~printer:string_of_float l (Ppo.action_log_prob ag o a))
        [ 1; 2; 3; 4; 5 ] );
    ( "the grab's probabilities add up to 1" >:: fun _ ->
      let ag = v2_hider () and o = Array.make 7 0.2 in
      let p g = exp (Ppo.action_log_prob ag o [| 0.; 0.; g |] -. Ppo.log_prob ~mean:(Array.sub (Ppo.mean ag o) 0 2) ~log_std:[| 0.; 0. |] [| 0.; 0. |]) in
      assert_equal ~cmp:feq ~printer:string_of_float 1. (p 0. +. p 1.) );
    ( "to_action and best_action" >:: fun _ ->
      let a = Ppo.to_action [| 1.; 2.; 1. |] in
      assert_bool "grab" a.grab;
      assert_vec ~x:1. ~y:2. a.dir;
      assert_bool "no grab entry" (not (Ppo.to_action [| 1.; 2. |]).grab);
      assert_bool "upgraded hider does not grab at first"
        (not (Ppo.best_action (upgraded ()) [| 0.1; 0.1; 0.1; 0.1; 0.1; 0.1; 0. |]).grab);
      assert_bool "but keeps holding once it holds"
        (Ppo.best_action (upgraded ()) [| 0.1; 0.1; 0.1; 0.1; 0.1; 0.1; 1. |]).grab );
    ( "write then read a V2 agent" >:: fun _ ->
      let ag = upgraded () in
      with_temp (fun file ->
          Weights.save file { seed = 1; repeat = 1; hider = Some ag; hunter = None };
          let ag' = Option.get (Weights.load file).hider in
          assert_equal Ppo.V2 (Ppo.version ag');
          let o = [| 0.3; 0.6; 0.2; 0.9; 0.1; 0.1; 1. |] in
          assert_floats (Ppo.mean ag o) (Ppo.mean ag' o);
          assert_equal ~cmp:feq (Ppo.value ag o) (Ppo.value ag' o)) );
    ( "read rejects other widths" >:: fun _ ->
      let rng = Random.State.make [| 1 |] in
      let reads policy value =
        with_temp (fun file ->
            let oc = open_out file in
            Mlp.write oc (Mlp.init rng policy);
            Mlp.write oc (Mlp.init rng value);
            output_string oc "log_std 0x0p+0 0x0p+0\n";
            close_out oc;
            let ic = Scanf.Scanning.open_in file in
            Fun.protect ~finally:(fun () -> Scanf.Scanning.close_in ic) (fun () ->
                match Ppo.read ic with _ -> true | exception Failure _ -> false))
      in
      assert_bool "V1" (reads [ 4; 5; 2 ] [ 4; 5; 1 ]);
      assert_bool "V2 grab" (reads [ 7; 5; 3 ] [ 7; 5; 1 ]);
      assert_bool "5 inputs" (not (reads [ 5; 5; 2 ] [ 5; 5; 1 ]));
      assert_bool "V1 with a grab" (not (reads [ 4; 5; 3 ] [ 4; 5; 1 ]));
      assert_bool "inputs differ" (not (reads [ 7; 5; 2 ] [ 4; 5; 1 ])) );
    ( "symmetry_loss counts the grab logit" >:: fun _ ->
      let ag = v2_hider () in
      let s = (fixed_samples7 ag).(0) in
      let mean_of xs = List.fold_left ( +. ) 0. xs /. float (List.length xs) in
      let policy =
        mean_of
          (List.concat_map
             (fun g ->
               let a = Ppo.mean ag (Ppo.flip_obs g s.obs) and b = Ppo.flip_act g (Ppo.mean ag s.obs) in
               Array.to_list (Array.map2 (fun x y -> (x -. y) ** 2.) a b))
             Ppo.flips)
      in
      let p, _ = Ppo.symmetry_loss (Ppo.learner ag) [| s |] in
      assert_equal ~cmp:feq ~printer:string_of_float policy p );
    torch "PyTorch losses match the OCaml ones for a V2 hider" (fun b ->
      let ag = v2_hider () in
      let s = fixed_samples7 ag in
      let l = Ppo.update b (Random.State.make [| 3 |]) (Ppo.learner ag) s in
      let (p, v), (sp, sv) = Ppo.torch_losses b l s in
      let p', v' = Ppo.losses l s and sp', sv' = Ppo.symmetry_loss l s in
      List.iter
        (fun (name, want, got) -> assert_equal ~msg:name ~cmp:feq ~printer:string_of_float want got)
        [ ("policy", p', p); ("value", v', v); ("policy asym", sp', sp); ("value asym", sv', sv) ] );
    torch "update makes a rewarded grab more likely" (fun b ->
      let ag = upgraded () in
      let o = [| 0.1; 0.2; 0.3; 0.4; 0.5; -0.5; 0. |] in
      let sample g adv =
        let a = [| 0.; 0.; g |] in
        { Ppo.obs = o; act = a; logp = Ppo.action_log_prob ag o a; adv; ret = 0. }
      in
      let batch = [| sample 1. 1.; sample 0. (-1.); sample 1. 1.; sample 0. (-1.) |] in
      let l =
        List.fold_left (fun l i -> Ppo.update b (Random.State.make [| i |]) l batch) (Ppo.learner ag) (List.init 20 Fun.id)
      in
      let before = (Ppo.mean ag o).(2) and after = (Ppo.mean (Ppo.agent l) o).(2) in
      assert_bool (Printf.sprintf "%f -> %f" before after) (after > before) );
    torch "update on a V2 hunter without grab works" (fun b ->
      let ag = Ppo.init ~version:Ppo.V2 (Random.State.make [| 2 |]) in
      let s = fixed_samples7 ag in
      let l = Ppo.update b (Random.State.make [| 3 |]) (Ppo.learner ag) s in
      let (p, v), _ = Ppo.torch_losses b l s in
      let p', v' = Ppo.losses l s in
      assert_equal ~cmp:feq ~printer:string_of_float p' p;
      assert_equal ~cmp:feq ~printer:string_of_float v' v );
  ]

(* the hider of the trained model in models/, whose noise has shrunk *)
let trained_hider () =
  Option.get (Weights.load "../models/2026-11-27-2000-rounds-seed-42.txt").hider

let models_noise () = Ppo.noise (trained_hider ())

let trainer_v2_tests =
  [
    ( "play_ppo with a V2 hider on the block map" >:: fun _ ->
      let _, _, ex =
        Trainer.play_ppo (Random.State.make [| 0 |]) ~time_limit:3. ~hider:(Some (upgraded ()))
          ~hunter:(Some (Ppo.init ~version:Ppo.V2 (Random.State.make [| 4 |])))
          World.default
      in
      Array.iter
        (fun (s : Ppo.sample) ->
          assert_equal 7 (Array.length s.obs);
          assert_equal 3 (Array.length s.act))
        ex.hider;
      Array.iter (fun (s : Ppo.sample) -> assert_equal 2 (Array.length s.act)) ex.hunter );
    ( "noise of a fresh agent is 1, reset_noise brings it back" >:: fun _ ->
      assert_floats [| 1.; 1. |] (Ppo.noise (v1_agent ()));
      let m = models_noise () in
      assert_bool "a trained model's noise is below 1" (m.(0) < 1. && m.(1) < 1.) );
    ( "reset_noise keeps the mean move and value" >:: fun _ ->
      let ag = trained_hider () in
      let ag' = Ppo.reset_noise ag and o = [| 0.1; 0.2; 0.3; 0.4 |] in
      assert_floats [| 1.; 1. |] (Ppo.noise ag');
      assert_floats (Ppo.mean ag o) (Ppo.mean ag' o);
      assert_equal ~cmp:feq (Ppo.value ag o) (Ppo.value ag' o) );
    ( "watch counts steps, carrying and grabs" >:: fun _ ->
      let wt = Trainer.watch () in
      let w0 = with_blocks [ r 12. 0. 10. 10. ] (World.init ~walls:[] ~entities:[ mk 0. 0. ]) in
      let g = ref (Game.init ~time_limit:long w0 [ doing ~grab:true Vec2d.zero ]) in
      Trainer.start_round wt;
      for _ = 1 to 3 do
        let g', o = Game.step !g dt in
        g := g';
        Trainer.count_step wt g' o
      done;
      assert_equal ~cmp:feq ~printer:string_of_float 1. (Trainer.carry_rate wt);
      assert_equal ~cmp:feq ~printer:string_of_float 1. (Trainer.grabs_per_round wt) );
    ( "an empty watch reports 0" >:: fun _ ->
      let wt = Trainer.watch () in
      assert_equal 0. (Trainer.carry_rate wt);
      assert_equal 0. (Trainer.grabs_per_round wt) );
    ( "play calls on_step every step" >:: fun _ ->
      let n = ref 0 in
      let g = Game.init ~time_limit:(3. *. Trainer.dt) (World.init ~walls:[] ~entities:[ mk 0. 0. ]) [ stay ] in
      let _ = Trainer.play ~on_step:(fun _ _ -> incr n) g in
      assert_equal ~printer:string_of_int 4 !n );
    ( "best_player plays the best action" >:: fun _ ->
      let ag = upgraded () in
      let module P = (val Trainer.best_player ag) in
      let hider = List.hd (World.entities block_world) in
      let a = P.decide block_world hider in
      let b = Ppo.best_action ag (Ppo.observe_v2 block_world hider) in
      assert_vec ~x:b.dir.x ~y:b.dir.y a.dir;
      assert_equal b.grab a.grab );
    ( "V1 agents still play the classic map" >:: fun _ ->
      let o, _, ex =
        Trainer.play_ppo (Random.State.make [| 0 |]) ~time_limit:2. ~hider:(Some (v1_agent ()))
          ~hunter:None World.classic
      in
      assert_bool "finished" (o <> Game.Ongoing);
      Array.iter (fun (s : Ppo.sample) -> assert_equal 4 (Array.length s.obs)) ex.hider );
  ]

(* [Menu.classic]: Classic and Blocks always win; Auto plays a model from
   before blocks (V1) on the classic map and anything else on blocks *)
let menu_tests =
  let choices map = Menu.{ play_hunter = false; ai = None; map; time = 20. } in
  let v1 = Some (Weights.load "../models/2026-11-27-2000-rounds-seed-42.txt") in
  let v2 =
    let ag = Ppo.init ~version:Ppo.V2 (Random.State.make [| 0 |]) in
    Some Weights.{ seed = 0; hider = Some ag; hunter = None; repeat = 1 }
  in
  [
    ( "Classic is classic, even for a V2 model" >:: fun _ ->
      assert_bool "greedy" (Menu.classic (choices Classic) None);
      assert_bool "v2" (Menu.classic (choices Classic) v2) );
    ( "Blocks is blocks, even for a V1 model" >:: fun _ ->
      assert_bool "greedy" (not (Menu.classic (choices Blocks) None));
      assert_bool "v1" (not (Menu.classic (choices Blocks) v1)) );
    ( "Auto with greedy is blocks" >:: fun _ ->
      assert_bool "blocks" (not (Menu.classic (choices Auto) None)) );
    ( "Auto with a V1 model is classic" >:: fun _ ->
      assert_bool "classic" (Menu.classic (choices Auto) v1) );
    ( "Auto with a V2 model is blocks" >:: fun _ ->
      assert_bool "blocks" (not (Menu.classic (choices Auto) v2)) );
  ]

(* [Menu.opponent_name]: greedy, the oldest and newest shipped models
   whatever their folder, and an unknown model by its file name *)
let opponent_name_tests =
  let named name ai expected =
    name >:: fun _ -> assert_equal ~printer:Fun.id expected (Menu.opponent_name ai)
  in
  [
    named "greedy" None "Greedy (no training)";
    named "oldest model" (Some "models/2026-11-27-2000-rounds-seed-42.txt")
      "Lv 1: First AI (classic)";
    named "newest model is the smartest" (Some "models/blocks-smooth.txt")
      "Lv 5: Smartest (newest)";
    named "folder does not matter" (Some "../models/blocks-waypoint.txt") "Lv 4: Pathfinder";
    named "unknown model keeps its file name" (Some "models/history/hider-detour3.txt")
      "hider-detour3";
  ]

(* ---------- Start ---------- *)

(* [Start.button_at]: the middle of each button, the edges of the start
   button (left and top in, right and bottom out), the gap between help and
   quit, and outside the popup. Figma: start (573, 531) 178 x 56, help
   (529, 611) 127 x 56, quit (672, 611) 123 x 56 *)
let start_tests =
  let at name x y expected =
    name >:: fun _ ->
    assert_equal ~printer:(function
      | Some Start.Play -> "Play"
      | Some Start.Help -> "Help"
      | Some Start.Quit -> "Quit"
      | None -> "None")
      expected (Start.button_at x y)
  in
  [
    at "middle of start" 662. 559. (Some Start.Play);
    at "middle of help" 592. 639. (Some Start.Help);
    at "middle of quit" 733. 639. (Some Start.Quit);
    at "top-left corner of start is in" 573. 531. (Some Start.Play);
    at "right edge of start is out" 751. 559. None;
    at "bottom edge of start is out" 662. 587. None;
    at "between help and quit" 664. 639. None;
    at "outside the popup" 10. 10. None;
  ]

(* ---------- Ui ---------- *)

(* [Ui.box] moves Figma's numbers onto the canvas; [Ui.find] picks the
   first button that has the pixel, so an overlap goes to the earlier one *)
let ui_tests =
  let r = Ui.box (100., 200.) 10. 20. 30. 40. in
  [
    ( "box adds the popup's corner" >:: fun _ ->
      assert_equal ~printer:string_of_float 110. r.pos.x;
      assert_equal ~printer:string_of_float 220. r.pos.y );
    ( "box keeps the size" >:: fun _ ->
      assert_equal ~printer:string_of_float 30. r.w;
      assert_equal ~printer:string_of_float 40. r.h );
    ( "find picks the first of two overlapping buttons" >:: fun _ ->
      let buttons = [ ("a", r); ("b", r) ] in
      assert_equal (Some "a") (Ui.find buttons 120. 230.) );
    ( "find with no buttons is None" >:: fun _ ->
      assert_equal None (Ui.find [] 120. 230.) );
  ]

(* ---------- Chip ---------- *)

(* [Chip.flow] with a pretend font 10 wide per letter, from (100, 200):
   "ab" is 20 + 36 = 56 wide, "abc" 66 *)
let chip_tests =
  let text_w s = 10. *. float (String.length s) in
  let show (r : Rect.t) = Printf.sprintf "(%g, %g) %g x %g" r.pos.x r.pos.y r.w r.h in
  let rect x y w = Rect.{ pos = Vec2d.{ x; y }; w; h = Chip.height } in
  let flow name max_w labels expected =
    name >:: fun _ ->
    assert_equal ~printer:(fun rs -> String.concat "; " (List.map show rs))
      expected
      (Chip.flow ~text_w ~x:100. ~y:200. ~max_w labels)
  in
  [
    ( "width is the text and 18 on each side" >:: fun _ ->
      assert_equal ~printer:string_of_float 66. (Chip.width text_w "abc") );
    flow "no chips" 600. [] [];
    flow "the first chip starts the first line" 600. [ "ab" ] [ rect 100. 200. 56. ];
    flow "the next chip goes 8 to the right" 600. [ "ab"; "abc" ]
      [ rect 100. 200. 56.; rect 164. 200. 66. ];
    flow "a chip that ends exactly at the edge stays" 130. [ "ab"; "abc" ]
      [ rect 100. 200. 56.; rect 164. 200. 66. ];
    flow "a chip past the edge starts the next line, 47 down" 129. [ "ab"; "abc" ]
      [ rect 100. 200. 56.; rect 100. 247. 66. ];
    flow "a chip too wide for any line still gets the first spot" 10. [ "abc" ]
      [ rect 100. 200. 66. ];
    flow "after a too-wide chip the next one wraps" 10. [ "abc"; "ab" ]
      [ rect 100. 200. 66.; rect 100. 247. 56. ];
    flow "three lines" 60. [ "ab"; "ab"; "ab" ]
      [ rect 100. 200. 56.; rect 100. 247. 56.; rect 100. 294. 56. ];
  ]

(* ---------- Over ---------- *)

let over_tests =
  let cactus =
    Over.
      { play_hunter = false; opponent = "Greedy"; classic = false; time_limit = 20. }
  in
  let camel = { cactus with play_hunter = true } in
  let show_popup = function
    | Some Display.Win_cactus -> "Win_cactus"
    | Some Display.Win_camel -> "Win_camel"
    | Some Display.Lose_cactus -> "Lose_cactus"
    | Some Display.Lose_camel -> "Lose_camel"
    | Some _ -> "another popup"
    | None -> "None"
  in
  let popup name r o expected =
    name >:: fun _ -> assert_equal ~printer:show_popup expected (Over.popup r o)
  in
  let sub name r o time_left expected =
    name >:: fun _ ->
    assert_equal ~printer:Fun.id expected (Over.subline r o ~time_left)
  in
  let survived name r time_left expected =
    name >:: fun _ ->
    assert_equal ~printer:Fun.id expected (Over.time_survived r ~time_left)
  in
  (* Figma: play again (421.5, 704) 187 x 56, menu (624.5, 704) 139 x 56,
     quit (779.5, 704) 123 x 56 *)
  let at name x y expected =
    name >:: fun _ ->
    assert_equal ~printer:(function
      | Some Over.Play_again -> "Play_again"
      | Some Over.Menu -> "Menu"
      | Some Over.Quit -> "Quit"
      | None -> "None")
      expected (Over.button_at x y)
  in
  [
    popup "cactus survives: win" cactus Game.Hiders_win (Some Display.Win_cactus);
    popup "cactus caught: lose" cactus Game.Hunters_win (Some Display.Lose_cactus);
    popup "camel catches: win" camel Game.Hunters_win (Some Display.Win_camel);
    popup "camel runs out of time: lose" camel Game.Hiders_win
      (Some Display.Lose_camel);
    popup "no popup while the round goes on" cactus Game.Ongoing None;
    sub "win as cactus: the time limit" cactus Game.Hiders_win 0.
      "20s on the clock, and the camel never touched you.";
    sub "win as cactus: a limit that is not whole"
      { cactus with time_limit = 12.5 } Game.Hiders_win 0.
      "12.5s on the clock, and the camel never touched you.";
    sub "win as camel: seconds taken, rounded down" camel Game.Hunters_win 7.4
      "you caught the yummy cactus in 12s!";
    sub "lose as cactus: seconds left, rounded up" cactus Game.Hunters_win 7.4
      "caught with 8s left. so close!";
    sub "lose as cactus: taken and left add up to the limit" cactus
      Game.Hunters_win 7.5 "caught with 8s left. so close!";
    sub "lose as camel: no time left" camel Game.Hiders_win 0.
      "lost with 0s left. so close!";
    sub "no subline while the round goes on" cactus Game.Ongoing 5. "";
    survived "the whole time" cactus 0. "20 s / 20 s";
    survived "part of the time, rounded down" cactus 7.4 "12 s / 20 s";
    survived "taken and left add up to the limit" cactus 7.5 "12 s / 20 s";
    survived "almost none of a long round" { cactus with time_limit = 100. } 99.9
      "0 s / 100 s";
    at "middle of play again" 515. 732. (Some Over.Play_again);
    at "middle of menu" 694. 732. (Some Over.Menu);
    at "middle of quit" 841. 732. (Some Over.Quit);
    at "top-left corner of play again is in" 421.5 704. (Some Over.Play_again);
    at "right edge of quit is out" 902.5 732. None;
    at "bottom edge of menu is out" 694. 760. None;
    at "between play again and menu" 616. 732. None;
    at "outside the popup" 10. 10. None;
  ]

(* ---------- Rules ---------- *)

let rules_tests =
  (* one step of a lone speed-600 hider (10 units a step at full speed)
     doing [dir], grabbing if [grab], under [rules] *)
  let step_under ?(grab = false) ?(bs = []) rules dir =
    let w = with_blocks bs (World.init ~walls:[] ~entities:[ mk 0. 0. ]) in
    let g = Game.init ~rules ~time_limit:long w [ doing ~grab dir ] in
    nth_entity (Game.world (fst (Game.step g dt))) 0
  in
  [
    ( "of_name finds every rule set by name" >:: fun _ ->
      List.iter
        (fun (r : Rules.t) -> assert_equal (Some r) (Rules.of_name r.name))
        Rules.all;
      assert_equal None (Rules.of_name "nope") );
    ( "current is the default speeds and carry factor" >:: fun _ ->
      assert_equal ~cmp:feq Game.carry_factor Rules.current.carry_factor;
      List.iter
        (fun (e : Entity.t) ->
          assert_equal ~cmp:feq ~printer:string_of_float
            (match e.role with Hider -> Rules.current.hider_speed | Hunter -> Rules.current.hunter_speed)
            e.speed)
        (World.entities World.default) );
    ( "apply sets speeds by role and nothing else" >:: fun _ ->
      let w = Rules.apply Rules.classic World.default in
      List.iter2
        (fun (a : Entity.t) (b : Entity.t) ->
          assert_equal { a with speed = b.speed } b;
          assert_equal ~cmp:feq
            (match a.role with Hider -> 120. | Hunter -> 90.)
            b.speed)
        (World.entities World.default) (World.entities w);
      assert_equal (World.blocks World.default) (World.blocks w) );
    ( "throttle: a short move is slower" >:: fun _ ->
      assert_pos ~x:2.5 ~y:0. (step_under Rules.current (v 0.25 0.)) );
    ( "no throttle: a short move is full speed" >:: fun _ ->
      assert_pos ~x:10. ~y:0. (step_under Rules.classic (v 0.25 0.));
      assert_pos ~x:10. ~y:0. (step_under Rules.rebalanced (v 0.25 0.)) );
    ( "carrying uses the rules' carry factor" >:: fun _ ->
      let carry rules = step_under ~grab:true ~bs:[ r 12. 0. 10. 10. ] rules right in
      assert_pos ~x:6. ~y:0. (carry Rules.classic);
      assert_pos ~x:8.5 ~y:0. (carry Rules.current) );
  ]

(* ---------- Pathfind ---------- *)

(* a 20-unit entity's grid on [w] *)
let grid20 w = Pathfind.for_entity w (mk ~size:20. 0. 0.)
let classic_grid = grid20 World.classic

(* every point of [ps] is free and each step to the next is clear *)
let assert_walkable g ps =
  List.iter (fun p -> assert_bool "point is free" (Pathfind.free g p)) ps;
  let rec steps = function
    | a :: (b :: _ as rest) ->
        assert_bool "step is clear" (Pathfind.clear g a b);
        steps rest
    | _ -> ()
  in
  steps ps

(* the classic map's middle wall (x 190-210, y 100-300) is between these *)
let west = v 100. 200.
let east = v 300. 200.

let pathfind_tests =
  [
    ( "build rejects no obstacles" >:: fun _ ->
      assert_raises (Invalid_argument "Pathfind.build: no obstacles") (fun () ->
          Pathfind.build ~size:20. []) );
    ( "free: open floor yes, overlapping a wall no, flush with it yes" >:: fun _ ->
      assert_bool "open" (Pathfind.free classic_grid west);
      assert_bool "in the wall" (not (Pathfind.free classic_grid (v 195. 200.)));
      assert_bool "flush" (Pathfind.free classic_grid (v 180. 200.)) );
    ( "clear: through the middle wall no, along it yes" >:: fun _ ->
      assert_bool "through" (not (Pathfind.clear classic_grid west east));
      assert_bool "flush along it" (Pathfind.clear classic_grid (v 180. 120.) (v 180. 280.));
      assert_bool "open floor" (Pathfind.clear classic_grid (v 50. 50.) (v 350. 50.)) );
    ( "clear: a box 1 unit too wide to pass a gap is stopped" >:: fun _ ->
      (* a 21-wide box cannot pass between walls 20 apart *)
      let g =
        Pathfind.build ~size:21.
          [ r 0. 0. 100. 10.; r 0. 90. 100. 10.; r 40. 10. 10. 30.; r 40. 60. 10. 30. ]
      in
      assert_bool "gap" (not (Pathfind.clear g (v 20. 50.) (v 80. 50.))) );
    ( "path around the middle wall: walkable, ends near both points" >:: fun _ ->
      match Pathfind.path classic_grid ~from:west ~to_:east with
      | None -> assert_failure "no path"
      | Some ps ->
          assert_walkable classic_grid ps;
          assert_bool "starts near west" (Vec2d.dist (List.hd ps) west <= 10.);
          assert_bool "ends near east" (Vec2d.dist (List.nth ps (List.length ps - 1)) east <= 10.);
          assert_bool "goes around the wall's end"
            (List.exists (fun (p : Vec2d.t) -> p.y <= 90. || p.y >= 310.) ps) );
    ( "distance around the wall: longer than straight, shorter than a detour" >:: fun _ ->
      match Pathfind.distance classic_grid ~from:west ~to_:east with
      | None -> assert_failure "no path"
      | Some d ->
          (* over an end of the wall: up to (180, 90), flat to (220, 90) so
             the box clears the wall, and down; with 8-direction moves that
             is 2 * (80 sqrt 2 + 30) + 40, about 326 *)
          assert_bool (Printf.sprintf "%f" d) (d > 300. && d < 330.) );
    ( "distance in the open is the straight distance" >:: fun _ ->
      match Pathfind.distance classic_grid ~from:(v 50. 50.) ~to_:(v 150. 50.) with
      | None -> assert_failure "no path"
      | Some d -> assert_equal ~cmp:feq ~printer:string_of_float 100. d );
    ( "no path into a closed room" >:: fun _ ->
      let g =
        Pathfind.build ~size:10.
          [ r 0. 0. 200. 10.; r 0. 190. 200. 10.; r 0. 0. 10. 200.; r 190. 0. 10. 200.;
            (* a room around (150, 150) *)
            r 120. 120. 60. 5.; r 120. 175. 60. 5.; r 120. 120. 5. 60.; r 175. 120. 5. 60. ]
      in
      assert_equal None (Pathfind.path g ~from:(v 40. 40.) ~to_:(v 150. 150.));
      assert_equal None (Pathfind.next_waypoint g ~from:(v 40. 40.) ~to_:(v 150. 150.)) );
    ( "next_waypoint in the open is the target" >:: fun _ ->
      assert_equal (Some (v 300. 50.))
        (Pathfind.next_waypoint classic_grid ~from:(v 50. 50.) ~to_:(v 300. 50.)) );
    ( "next_waypoint behind the wall is a clear point past its end" >:: fun _ ->
      match Pathfind.next_waypoint classic_grid ~from:west ~to_:east with
      | None -> assert_failure "no waypoint"
      | Some p ->
          assert_bool "clear from west" (Pathfind.clear classic_grid west p);
          assert_bool "not the target" (p <> east);
          (* the furthest visible point is past the wall's end *)
          assert_bool "around an end" (p.y < 100. || p.y > 300.) );
    ( "for_entity: blocks are obstacles, except the one carried" >:: fun _ ->
      let w = World.default and e = List.hd (World.hiders World.default) in
      (* the block centered on (100, 100) *)
      assert_bool "block in the way" (not (Pathfind.free (Pathfind.for_entity w e) (v 100. 100.)));
      let w = World.with_carrying w [ { hider = e.id; block = 0 } ] in
      assert_bool "carried block ignored" (Pathfind.free (Pathfind.for_entity w e) (v 100. 100.)) );
  ]

(* ---------- Chase_strategy ---------- *)

(* a 20-unit hider standing still with center [h] and a hunter with center
   [u] on [w]'s walls and blocks, under the current rules *)
let standoff w h u =
  let at role id (c : Vec2d.t) = { (List.find (fun (e : Entity.t) -> e.role = role) (World.entities w)) with pos = v (c.x -. 10.) (c.y -. 10.); id } in
  World.with_entities w [ at Entity.Hider 0 h; at Entity.Hunter 1 u ]

let chase_outcome ?(time_limit = 10.) hunter w =
  let g = Game.init ~time_limit w [ (module Strategy.Stay : Strategy.S); hunter ] in
  fst (Trainer.play g)

let chase_tests =
  [
    ( "direction: straight at a hider in the open, unit length" >:: fun _ ->
      let w = standoff World.classic (v 300. 50.) (v 50. 50.) in
      assert_vec ~x:1. ~y:0. (Chase_strategy.direction w (List.nth (World.entities w) 1)) );
    ( "direction: around the middle wall, not into it" >:: fun _ ->
      let w = standoff World.classic west east in
      let d = Chase_strategy.direction w (List.nth (World.entities w) 1) in
      assert_bool "has a vertical part" (Float.abs d.y > 0.3) );
    ( "direction: a hider runs like the greedy one" >:: fun _ ->
      let w = standoff World.classic west east in
      let h = List.hd (World.entities w) in
      assert_equal (Greedy_strategy.direction w h) (Chase_strategy.direction w h) );
    ( "greedy gets stuck behind the middle wall, chase does not" >:: fun _ ->
      let w = standoff World.classic west east in
      assert_equal ~printer:string_of_outcome Game.Hiders_win
        (chase_outcome (module Greedy_strategy) w);
      assert_equal ~printer:string_of_outcome Game.Hunters_win
        (chase_outcome (module Chase_strategy) w) );
    ( "chase catches a still hider from 30 random block-map starts" >:: fun _ ->
      List.iter
        (fun seed ->
          assert_equal ~msg:(string_of_int seed) ~printer:string_of_outcome Game.Hunters_win
            (chase_outcome (module Chase_strategy) (spawn seed)))
        (List.init 30 Fun.id) );
  ]

(* ---------- Ppo V3: wall sensors ---------- *)

let v3_hider () = Ppo.init ~version:Ppo.V3 ~grab:true (Random.State.make [| 5 |])

(* a 20-unit hider with center [c] on [w] *)
let hider_centered w (c : Vec2d.t) =
  let h = List.hd (World.hiders w) in
  let h = { h with pos = v (c.x -. 10.) (c.y -. 10.) } in
  (World.with_entities w (h :: World.hunters w), h)

(* [w] mirrored by (sx, sy): its entities and blocks (its walls are already
   symmetric on the maps used) *)
let mirror_world (sx, sy) w =
  let flip (p : Vec2d.t) size_x size_y =
    v (if sx < 0. then 400. -. p.x -. size_x else p.x) (if sy < 0. then 400. -. p.y -. size_y else p.y)
  in
  let carrying = World.carrying w in
  let w' =
    World.with_entities w
      (List.map (fun (e : Entity.t) -> { e with pos = flip e.pos e.size e.size }) (World.entities w))
  in
  let w' = World.with_blocks w' (List.map (fun (b : Rect.t) -> { b with pos = flip b.pos b.w b.h }) (World.blocks w)) in
  World.with_carrying w' carrying

let fixed_samples15 ag =
  let rng = Random.State.make [| 13 |] in
  let f () = Random.State.float rng 1. -. 0.5 in
  Array.init 600 (fun _ ->
      let obs = Array.init 15 (fun i -> if i = 6 then Float.round (f () +. 0.5) else f ()) in
      let act, logp = Ppo.act rng ag obs in
      { Ppo.obs; act; logp; adv = 3. *. f (); ret = f () +. 0.5 })

let ppo_v3_tests =
  [
    ( "init V3: 15 inputs, version, grab" >:: fun _ ->
      let ag = v3_hider () in
      assert_equal Ppo.V3 (Ppo.version ag);
      assert_bool "grabs" (Ppo.grabs ag);
      assert_equal 3 (Array.length (Ppo.mean ag (Array.make 15 0.1))) );
    ( "rays in the open hit the border; a block stops one" >:: fun _ ->
      (* center (70, 100): the block centered on (100, 100) starts 15 to the east *)
      let w, h = hider_centered World.default (v 70. 100.) in
      let rs = Ppo.rays w h in
      assert_equal ~cmp:feq ~printer:string_of_float (15. /. 400.) rs.(0);
      (* N: top border's inside edge at y 20 *)
      assert_equal ~cmp:feq ~printer:string_of_float (80. /. 400.) rs.(2);
      (* W: left border at x 20 *)
      assert_equal ~cmp:feq ~printer:string_of_float (50. /. 400.) rs.(4);
      (* S: the horizontal wall at y 190 *)
      assert_equal ~cmp:feq ~printer:string_of_float (90. /. 400.) rs.(6) );
    ( "rays: diagonal distance is along the ray" >:: fun _ ->
      (* NW from (60, 60) meets the corner region of the border at 40 * sqrt 2 *)
      let w, h = hider_centered World.default (v 60. 60.) in
      assert_equal ~cmp:feq ~printer:string_of_float (40. *. sqrt 2. /. 400.) (Ppo.rays w h).(3) );
    ( "rays: a ray grazing a wall's edge goes past it" >:: fun _ ->
      (* y = 60 is the top edge of the upper middle wall (y 60-160) *)
      let w, h = hider_centered World.default (v 60. 60.) in
      assert_equal ~cmp:feq ~printer:string_of_float (320. /. 400.) (Ppo.rays w h).(0) );
    ( "rays: the carried block is not an obstacle" >:: fun _ ->
      let w, h = hider_centered World.default (v 70. 100.) in
      let w = World.with_carrying w [ { hider = h.id; block = 0 } ] in
      (* past the block, on to the middle wall at x 190 *)
      assert_equal ~cmp:feq ~printer:string_of_float (120. /. 400.) (Ppo.rays w h).(0) );
    ( "rays: nothing in sight is capped at 1" >:: fun _ ->
      let h = List.hd (World.entities ppo_world) in
      assert_floats (Array.make 8 1.) (Ppo.rays ppo_world h) );
    ( "ray_features of known rays" >:: fun _ ->
      (* E NE N NW W SW S SE *)
      assert_floats
        [| (1. -. 5.) /. 2.; (7. -. 3.) /. 2.; 3.; 5.; 5.; (8. +. 2. -. 6. -. 4.) /. 4.; (8. +. 6. -. 2. -. 4.) /. 4.; (8. +. 4. -. 2. -. 6.) /. 4. |]
        (Ppo.ray_features [| 1.; 2.; 3.; 4.; 5.; 6.; 7.; 8. |]) );
    ( "observe_v3 is observe_v2 then the ray features" >:: fun _ ->
      let w, h = hider_centered World.default (v 60. 100.) in
      let o = Ppo.observe_v3 w h in
      assert_equal 15 (Array.length o);
      assert_floats (Ppo.observe_v2 w h) (Array.sub o 0 7);
      assert_floats (Ppo.ray_features (Ppo.rays w h)) (Array.sub o 7 8);
      assert_equal 15 (Array.length (Ppo.observation (v3_hider ()) w h)) );
    ( "obs_signs of 15: positions, flag, then the ray signs" >:: fun _ ->
      assert_floats
        [| -1.; 1.; -1.; 1.; -1.; 1.; 1.; -1.; 1.; 1.; 1.; 1.; -1.; 1.; -1. |]
        (Ppo.obs_signs (-1., 1.) 15);
      assert_floats
        [| 1.; -1.; 1.; -1.; 1.; -1.; 1.; 1.; -1.; 1.; 1.; 1.; 1.; -1.; -1. |]
        (Ppo.obs_signs (1., -1.) 15) );
    ( "observe_v3 of a mirrored world is the mirrored observation" >:: fun _ ->
      for_all_spawns (fun seed w ->
          List.iter
            (fun g ->
              let w' = mirror_world g w in
              List.iter2
                (fun e e' ->
                  assert_equal ~msg:(string_of_int seed) ~cmp:float_arrays_eq ~printer:float_array_printer
                    (Ppo.flip_obs g (Ppo.observe_v3 w e))
                    (Ppo.observe_v3 w' e'))
                (World.entities w) (World.entities w'))
            Ppo.flips) );
    ( "upgrade V2 to V3 plays and values exactly like the V2 agent" >:: fun _ ->
      let old = v2_hider () in
      let up = Ppo.upgrade ~target:Ppo.V3 (Random.State.make [| 9 |]) old in
      assert_equal Ppo.V3 (Ppo.version up);
      assert_bool "still grabs" (Ppo.grabs up);
      assert_floats [| 1.; 1. |] (Ppo.noise up);
      List.iter
        (fun seed ->
          let w = spawn seed in
          let e = List.hd (World.entities w) in
          assert_floats (Ppo.mean old (Ppo.observe_v2 w e)) (Ppo.mean up (Ppo.observe_v3 w e));
          assert_equal ~cmp:feq ~printer:string_of_float
            (Ppo.value old (Ppo.observe_v2 w e))
            (Ppo.value up (Ppo.observe_v3 w e)))
        (List.init 20 Fun.id) );
    ( "upgrade V1 hunter to V3 keeps its moves and does not grab" >:: fun _ ->
      let old = v1_agent () in
      let up = Ppo.upgrade ~target:Ppo.V3 (Random.State.make [| 9 |]) old in
      assert_bool "no grab" (not (Ppo.grabs up));
      let w = spawn 3 in
      let e = List.nth (World.entities w) 1 in
      assert_floats (Ppo.mean old (Ppo.observe w e)) (Ppo.mean up (Ppo.observe_v3 w e)) );
    ( "upgrade rejects a target that is not newer" >:: fun _ ->
      let msg = Invalid_argument "Ppo.upgrade: agent is already at that version or newer" in
      assert_raises msg (fun () -> Ppo.upgrade ~target:Ppo.V3 (Random.State.make [| 1 |]) (v3_hider ()));
      assert_raises msg (fun () -> Ppo.upgrade ~target:Ppo.V2 (Random.State.make [| 1 |]) (v3_hider ())) );
    ( "upgrade V1 to a grabbing V3: grab logit -2, plus hold_bonus while holding" >:: fun _ ->
      let up = Ppo.upgrade ~grab:true ~target:Ppo.V3 (Random.State.make [| 9 |]) (v1_agent ()) in
      assert_bool "grabs" (Ppo.grabs up);
      let o holding = Array.init 15 (fun i -> if i = 6 then holding else 0.1 *. float i) in
      assert_equal ~cmp:feq ~printer:string_of_float (-2.) (Ppo.mean up (o 0.)).(2);
      assert_equal ~cmp:feq ~printer:string_of_float (-2. +. Ppo.hold_bonus) (Ppo.mean up (o 1.)).(2) );
    ( "a V3 agent saves and loads back the same" >:: fun _ ->
      with_temp (fun file ->
          let ag = v3_hider () in
          Weights.save file { seed = 1; repeat = 1; hider = Some ag; hunter = None };
          let back = Option.get (Weights.load file).hider in
          assert_equal Ppo.V3 (Ppo.version back);
          let o = Array.init 15 (fun i -> 0.05 *. float i) in
          assert_floats (Ppo.mean ag o) (Ppo.mean back o);
          assert_equal ~cmp:feq (Ppo.value ag o) (Ppo.value back o)) );
    torch "V3: PyTorch losses and asymmetry match the OCaml ones" (fun b ->
      let ag = v3_hider () in
      let s = fixed_samples15 ag in
      let l = Ppo.update b (Random.State.make [| 3 |]) (Ppo.learner ag) s in
      let (p, v), (sp, sv) = Ppo.torch_losses b l s in
      let p', v' = Ppo.losses l s and sp', sv' = Ppo.symmetry_loss l s in
      List.iter
        (fun (name, want, got) -> assert_equal ~msg:name ~cmp:feq ~printer:string_of_float want got)
        [ ("policy", p', p); ("value", v', v); ("policy asym", sp', sp); ("value asym", sv', sv) ] );
  ]

(* ---------- path shaping ---------- *)

let path_shaping_tests =
  [
    ( "path_potential: minus the path distance over the arena" >:: fun _ ->
      let w = standoff World.classic west east in
      let d = Option.get (Pathfind.distance classic_grid ~from:east ~to_:west) in
      assert_equal ~cmp:feq ~printer:string_of_float (-.d /. 400.) (Trainer.path_potential w) );
    ( "path_potential: higher when closer along the path" >:: fun _ ->
      let far = standoff World.classic west east and near = standoff World.classic west (v 200. 60.) in
      assert_bool "closer is higher" (Trainer.path_potential near > Trainer.path_potential far) );
    ( "path_potential: 0 once the hider is caught" >:: fun _ ->
      let w = standoff World.classic west east in
      let w = World.with_entities w (List.map (fun (e : Entity.t) -> if e.role = Hider then dead e else e) (World.entities w)) in
      assert_equal ~cmp:feq 0. (Trainer.path_potential w) );
    ( "for_entity's cached wall grid gives the same paths as build" >:: fun _ ->
      List.iter
        (fun seed ->
          let w = spawn seed in
          let u = List.nth (World.entities w) 1 and h = List.hd (World.entities w) in
          let fresh = Pathfind.build ~size:u.size (World.walls w @ World.blocks w) in
          let from = center u and to_ = center h in
          assert_equal ~msg:(string_of_int seed)
            (Pathfind.path fresh ~from ~to_)
            (Pathfind.path (Pathfind.for_entity w u) ~from ~to_))
        (List.init 20 Fun.id) );
    ( "shaping is zero-sum and leaves the moves alone" >:: fun _ ->
      let round path_shaping =
        let ag seed = Some (Ppo.init ~version:Ppo.V3 (Random.State.make [| seed |])) in
        Trainer.play_ppo ~path_shaping (Random.State.make [| 0 |]) ~time_limit:5. ~hider:(ag 1)
          ~hunter:(ag 2) World.default
      in
      let o0, s0, plain = round 0. and o1, s1, shaped = round Trainer.path_shaping_coef in
      assert_equal o0 o1;
      assert_equal ~cmp:feq s0 s1;
      let acts (ex : Trainer.experience) = Array.map (fun (s : Ppo.sample) -> s.act) ex.hunter in
      assert_equal (acts plain) (acts shaped);
      (* returns are linear in the rewards, and the two sides decide on the
         same steps, so what shaping adds to one it takes from the other *)
      let diff side = Array.map2 (fun (a : Ppo.sample) (b : Ppo.sample) -> b.ret -. a.ret) (side plain) (side shaped) in
      let hunter = diff (fun ex -> ex.Trainer.hunter) and hider = diff (fun ex -> ex.Trainer.hider) in
      assert_bool "shaping changed something" (Array.exists (fun d -> Float.abs d > 1e-6) hunter);
      assert_floats hunter (Array.map (fun d -> -.d) hider) );
  ]

(* ---------- smoother movement: action repeat and correlated noise ---------- *)

(* the rewards that gave [samples] their advantages and returns under
   [Ppo.gae ~gamma ~lambda ~bootstrap]: GAE run backwards *)
let rewards_of ~gamma ~lambda ~bootstrap (samples : Ppo.sample array) =
  let n = Array.length samples in
  let v i = if i = n then bootstrap else samples.(i).ret -. samples.(i).adv in
  let adv i = if i = n then 0. else samples.(i).adv in
  Array.init n (fun i -> adv i -. (gamma *. lambda *. adv (i + 1)) -. (gamma *. v (i + 1)) +. v i)

(* a strategy that counts how often it is asked, and moves by the count *)
let counting () =
  let calls = ref 0 in
  ( calls,
    (module struct
      let decide _ _ =
        incr calls;
        Strategy.move (v (float !calls) 0.)
    end : Strategy.S) )

let repeat_round ?(time_limit = 60.) ?noise_halflife ?path_shaping ?on_step ~repeat ~hunter () =
  let ag seed = Some (Ppo.init ~version:Ppo.V3 (Random.State.make [| seed |])) in
  Trainer.play_ppo ?noise_halflife ?path_shaping ?on_step ~repeat (Random.State.make [| 0 |])
    ~time_limit ~hider:(ag 1) ~hunter:(if hunter then ag 2 else None) World.default

let smooth_tests =
  [
    ( "noise_rho: 0 when off, 0.5 after one halflife" >:: fun _ ->
      assert_equal ~cmp:feq 0. (Ppo.noise_rho ~halflife:0. ~dt:0.2 ());
      assert_equal ~cmp:feq 0.5 (Ppo.noise_rho ~halflife:0.2 ~dt:0.2 ());
      assert_equal ~cmp:feq (0.5 ** (0.2 /. Ppo.noise_halflife)) (Ppo.noise_rho ~dt:0.2 ()) );
    ( "act is act_with of fresh noise" >:: fun _ ->
      let ag = Ppo.init ~version:Ppo.V2 ~grab:true (Random.State.make [| 4 |]) in
      let o = Ppo.observe_v2 ppo_world (List.hd (World.entities ppo_world)) in
      List.iter
        (fun seed ->
          let a, l = Ppo.act (Random.State.make [| seed |]) ag o in
          let rng = Random.State.make [| seed |] in
          let noise = Ppo.next_noise rng ~rho:0. None in
          let a', l' = Ppo.act_with rng ag ~noise o in
          assert_floats a a';
          assert_equal ~cmp:feq l l')
        [ 1; 2; 3 ] );
    ( "next_noise: rho * prev + sqrt (1 - rho^2) * fresh" >:: fun _ ->
      let fresh = Ppo.next_noise (Random.State.make [| 8 |]) ~rho:0. None in
      let p = [| 1.5; -0.25 |] and rho = 0.6 in
      let got = Ppo.next_noise (Random.State.make [| 8 |]) ~rho (Some p) in
      assert_floats (Array.mapi (fun i z -> (rho *. p.(i)) +. (sqrt (1. -. (rho *. rho)) *. z)) fresh) got;
      assert_floats fresh (Ppo.next_noise (Random.State.make [| 8 |]) ~rho:0. (Some p)) );
    ( "next_noise stays standard normal, correlated rho from step to step" >:: fun _ ->
      let rng = Random.State.make [| 2 |] and rho = 0.9 and n = 40000 in
      let xs = Array.make n 0. in
      let prev = ref None in
      for i = 0 to n - 1 do
        let z = Ppo.next_noise rng ~rho !prev in
        prev := Some z;
        xs.(i) <- z.(0)
      done;
      let mean = Array.fold_left ( +. ) 0. xs /. float n in
      let var = Array.fold_left (fun a x -> a +. ((x -. mean) ** 2.)) 0. xs /. float n in
      let lag = ref 0. in
      for i = 1 to n - 1 do
        lag := !lag +. ((xs.(i) -. mean) *. (xs.(i - 1) -. mean))
      done;
      let corr = !lag /. float (n - 1) /. var in
      assert_bool (Printf.sprintf "mean %g" mean) (Float.abs mean < 0.1);
      assert_bool (Printf.sprintf "variance %g" var) (Float.abs (var -. 1.) < 0.1);
      assert_bool (Printf.sprintf "lag-1 correlation %g" corr) (Float.abs (corr -. rho) < 0.03) );
    ( "noisy_player with the defaults plays as Ppo.act does" >:: fun _ ->
      let ag = Ppo.init ~version:Ppo.V2 ~grab:true (Random.State.make [| 4 |]) in
      let e = List.hd (World.entities ppo_world) in
      let module P = (val Trainer.noisy_player (Random.State.make [| 5 |]) ag) in
      let rng = Random.State.make [| 5 |] in
      for _ = 1 to 3 do
        let want = Ppo.to_action (fst (Ppo.act rng ag (Ppo.observation ag ppo_world e))) in
        assert_equal want (P.decide ppo_world e)
      done );
    ( "noisy_player at scale 0 plays the mean move" >:: fun _ ->
      let ag = Ppo.init ~version:Ppo.V2 (Random.State.make [| 4 |]) in
      let e = List.hd (World.entities ppo_world) in
      let module P = (val Trainer.noisy_player ~scale:0. ~rho:0.5 (Random.State.make [| 5 |]) ag) in
      assert_equal (Ppo.best_action ag (Ppo.observation ag ppo_world e)) (P.decide ppo_world e) );
    ( "repeat asks every n calls, for each entity apart" >:: fun _ ->
      let calls, s = counting () in
      let module R = (val Trainer.repeat ~every:3 s) in
      let a = mk ~id:0 0. 0. and b = mk ~id:1 50. 50. in
      let xs e = List.init 7 (fun _ -> (R.decide ppo_world e).dir.x) in
      assert_equal ~printer:(fun l -> String.concat "," (List.map string_of_float l))
        [ 1.; 1.; 1.; 2.; 2.; 2.; 3. ] (xs a);
      assert_equal ~printer:(fun l -> String.concat "," (List.map string_of_float l))
        [ 4.; 4.; 4.; 5.; 5.; 5.; 6. ] (xs b);
      assert_equal 6 !calls );
    ( "repeat ~every:1 asks every time" >:: fun _ ->
      let calls, s = counting () in
      let module R = (val Trainer.repeat ~every:1 s) in
      for _ = 1 to 4 do ignore (R.decide ppo_world (mk 0. 0.)) done;
      assert_equal 4 !calls );
    ( "repeat rejects every < 1" >:: fun _ ->
      assert_raises (Invalid_argument "Trainer.repeat: every must be at least 1") (fun () ->
          Trainer.repeat ~every:0 (module Strategy.Stay)) );
    ( "play_ppo rejects repeat < 1" >:: fun _ ->
      assert_raises (Invalid_argument "Trainer.play_ppo: repeat must be at least 1") (fun () ->
          repeat_round ~repeat:0 ~hunter:false ()) );
    ( "play_ppo ~repeat:4: one sample per 4 steps, moves held in between" >:: fun _ ->
      let moves = ref [] and last = ref None in
      let on_step g _ =
        let p = (List.hd (World.hiders (Game.world g))).pos in
        (match !last with Some q -> moves := Vec2d.sub p q :: !moves | None -> ());
        last := Some p
      in
      let _, secs, ex = repeat_round ~time_limit:2. ~on_step ~repeat:4 ~hunter:true () in
      let steps = int_of_float (Float.round (secs /. Trainer.dt)) in
      assert_equal ~printer:string_of_int ((steps + 3) / 4) (Array.length ex.hider);
      assert_equal ~printer:string_of_int ((steps + 3) / 4) (Array.length ex.hunter);
      (* a change of move can only come on the first step of a decision *)
      let moves = Array.of_list (List.rev !moves) in
      Array.iteri
        (fun i d ->
          (* moves.(i) is step i + 1 *)
          if i > 0 && (i + 1) mod 4 <> 0 && Vec2d.dist d moves.(i - 1) > 1e-6 then
            (* only a wall or block may cut a held move short *)
            assert_bool (Printf.sprintf "step %d changed course" (i + 1))
              (Vec2d.len d < Vec2d.len moves.(i - 1) +. 1e-6))
        moves );
    ( "play_ppo ~repeat:4: a caught hider's decisions earn their steps' discounted survival" >:: fun _ ->
      let o, secs, ex = repeat_round ~repeat:4 ~hunter:false () in
      assert_equal Game.Hunters_win o;
      let steps = int_of_float (Float.round (secs /. Trainer.dt)) in
      let g = Ppo.gamma ~dt:Trainer.dt in
      let gk = Ppo.gamma ~dt:(4. *. Trainer.dt) and lk = Ppo.lambda ~dt:(4. *. Trainer.dt) in
      let want =
        Array.init (Array.length ex.hider) (fun d ->
            let r = ref 0. in
            for j = 0 to 3 do
              (* every step but the catching one, the last, is survived *)
              if (4 * d) + j < steps - 1 then r := !r +. ((g ** float j) *. (1. -. g))
            done;
            !r)
      in
      assert_floats want (rewards_of ~gamma:gk ~lambda:lk ~bootstrap:0. ex.hider) );
    ( "play_ppo ~repeat:4: path shaping is paid once per decision" >:: fun _ ->
      let worlds = ref [] in
      let on_step g o = if o <> Game.Hiders_win then worlds := Game.world g :: !worlds in
      let _, _, plain = repeat_round ~time_limit:5.1 ~repeat:4 ~hunter:true () in
      let o, _, shaped =
        repeat_round ~time_limit:5.1 ~path_shaping:0.5 ~on_step ~repeat:4 ~hunter:true ()
      in
      assert_equal ~msg:"cut off by time, mid-decision" Game.Hiders_win o;
      (* the world before each step, then after the last *)
      let ws = Array.of_list (World.default :: List.rev !worlds) in
      let steps = Array.length ws - 1 in
      assert_bool "the last decision is cut short" (steps mod 4 <> 0);
      let g = Ppo.gamma ~dt:Trainer.dt in
      let phi i = Trainer.path_potential ws.(i) in
      let want =
        Array.init ((steps + 3) / 4) (fun d ->
            let first = 4 * d and last = min steps ((4 * d) + 4) in
            0.5 *. (((g ** float (last - first)) *. phi last) -. phi first))
      in
      let gk = Ppo.gamma ~dt:(4. *. Trainer.dt) and lk = Ppo.lambda ~dt:(4. *. Trainer.dt) in
      (* same moves, so the bootstrap value is the same and cancels *)
      let r ex = rewards_of ~gamma:gk ~lambda:lk ~bootstrap:0. ex.Trainer.hunter in
      assert_floats want (Array.map2 ( -. ) (r shaped) (r plain)) );
    ( "play_ppo ~noise_halflife: other moves, each with its own Gaussian log density" >:: fun _ ->
      let ag = Ppo.init ~version:Ppo.V3 (Random.State.make [| 1 |]) in
      let _, _, fresh = repeat_round ~time_limit:2. ~repeat:2 ~hunter:true () in
      let _, _, swept = repeat_round ~time_limit:2. ~noise_halflife:0.5 ~repeat:2 ~hunter:true () in
      assert_bool "different moves" (fresh.hider.(3).act <> swept.hider.(3).act);
      Array.iter
        (fun (s : Ppo.sample) -> assert_equal ~cmp:feq (Ppo.action_log_prob ag s.obs s.act) s.logp)
        swept.hider );
    ( "play_ppo ~noise_halflife: consecutive noise is correlated" >:: fun _ ->
      (* fixed observations aside, the move minus its mean is the noise *)
      let ag = Ppo.init ~version:Ppo.V3 (Random.State.make [| 1 |]) in
      let corr halflife =
        let _, _, ex = repeat_round ~time_limit:30. ~noise_halflife:halflife ~repeat:1 ~hunter:true () in
        let z = Array.map (fun (s : Ppo.sample) -> s.act.(0) -. (Ppo.mean ag s.obs).(0)) ex.hider in
        let n = Array.length z in
        let num = ref 0. and den = ref 0. in
        for i = 1 to n - 1 do
          num := !num +. (z.(i) *. z.(i - 1));
          den := !den +. (z.(i) *. z.(i))
        done;
        !num /. !den
      in
      assert_bool "fresh noise is uncorrelated" (Float.abs (corr 0.) < 0.2);
      assert_bool "swept noise is" (corr 0.5 > 0.8) );
    ( "forced_detour: a block in the way makes the hunter go around" >:: fun _ ->
      let d = Trainer.forced_detour (shield_world (90., 30.) (90., 150.)) in
      assert_bool (Printf.sprintf "detour %g" d) (d > 10. && d < infinity) );
    ( "forced_detour: none on a clear line" >:: fun _ ->
      assert_equal ~cmp:feq ~printer:string_of_float 0.
        (Trainer.forced_detour (shield_world (90., 30.) (150., 30.))) );
    ( "forced_detour: infinite when the blocks cut the hunter off, 0 once caught" >:: fun _ ->
      (* a 100 x 40 corridor sealed in the middle by a block *)
      let wall x y w h = Rect.{ pos = Vec2d.{ x; y }; w; h } in
      let walls = [ wall (-10.) (-10.) 10. 60.; wall 100. (-10.) 10. 60.; wall 0. (-10.) 100. 10.; wall 0. 40. 100. 10. ] in
      let w =
        World.init ~walls
          ~entities:[ mk ~id:0 ~role:Entity.Hider 85. 15.; mk ~id:1 ~role:Entity.Hunter 5. 15. ]
      in
      assert_equal ~cmp:feq 0. (Trainer.forced_detour w);
      let sealed = World.with_blocks w [ wall 45. 0. 10. 40. ] in
      assert_equal infinity (Trainer.forced_detour sealed);
      let caught =
        World.with_entities sealed (List.map (fun (e : Entity.t) -> if e.role = Hider then dead e else e) (World.entities sealed))
      in
      assert_equal ~cmp:feq 0. (Trainer.forced_detour caught) );
    ( "play_ppo detour bonus raises the hider's returns, same moves" >:: fun _ ->
      let w = shield_world (90., 30.) (90., 150.) in
      let round detour =
        Trainer.play_ppo ~detour (Random.State.make [| 0 |]) ~time_limit:1.
          ~hider:(Some (Ppo.init ~version:V2 ~grab:true (Random.State.make [| 1 |])))
          ~hunter:None w
      in
      let _, s0, e0 = round 0. and _, s1, e1 = round 1. in
      assert_equal ~cmp:feq s0 s1;
      assert_floats
        (Array.map (fun (s : Ppo.sample) -> s.obs.(0)) e0.hider)
        (Array.map (fun (s : Ppo.sample) -> s.obs.(0)) e1.hider);
      assert_bool "first return higher with the bonus" (e1.hider.(0).ret > e0.hider.(0).ret +. 1e-6) );
    ( "watch ~detours counts detours; plain watch does not" >:: fun _ ->
      let g = Game.init ~time_limit:1. (shield_world (90., 30.) (90., 150.)) [ (module Strategy.Stay); (module Strategy.Stay) ] in
      let g, o = Game.step g Trainer.dt in
      let on = Trainer.watch ~detours:true () and off = Trainer.watch () in
      Trainer.count_step on g o;
      Trainer.count_step off g o;
      assert_equal ~cmp:feq 1. (Trainer.detour_rate on);
      assert_bool "average detour" (Trainer.average_detour on > 10.);
      assert_equal ~cmp:feq 0. (Trainer.cut_off_rate on);
      assert_equal ~cmp:feq 0. (Trainer.detour_rate off);
      assert_equal ~cmp:feq 0. (Trainer.average_detour off) );
    ( "Rules.boxes: current without the carry slowdown" >:: fun _ ->
      assert_equal { Rules.current with name = "boxes"; carry_factor = 1. } Rules.boxes;
      assert_equal (Some Rules.boxes) (Rules.of_name "boxes") );
    ( "Rules.fair: boxes with the hunter at 122" >:: fun _ ->
      assert_equal { Rules.boxes with name = "fair"; hunter_speed = 122. } Rules.fair;
      assert_equal (Some Rules.fair) (Rules.of_name "fair") );
    ( "Spawn.near_block: the hider starts in grab reach of a block, far from the hunter" >:: fun _ ->
      List.iter
        (fun seed ->
          let rng = Random.State.make [| seed |] in
          let hold = seed mod 2 = 0 in
          let w = Spawn.near_block ~hold rng (spawn seed) in
          let h = List.hd (World.hiders w) and u = List.hd (World.hunters w) in
          let box = Entity.hitbox h in
          let grown = Rect.{ pos = Vec2d.{ x = box.pos.x -. 4.; y = box.pos.y -. 4. }; w = box.w +. 8.; h = box.h +. 8. } in
          let msg = string_of_int seed in
          assert_bool msg (List.exists (fun b -> Rect.overlaps grown b) (World.blocks w));
          assert_bool msg (List.for_all (fun o -> not (Rect.overlaps o box)) (World.walls w @ World.blocks w));
          assert_bool msg (Vec2d.dist (center h) (center u) >= 100.);
          assert_equal ~msg (if hold then 1 else 0) (List.length (World.carrying w));
          (* and the game agrees it can grab: holding Space keeps or takes it *)
          let grab : (module Strategy.S) =
            (module struct let decide _ _ = Strategy.{ dir = Vec2d.zero; grab = true } end)
          in
          let g = Game.init ~time_limit:1. w [ grab; (module Strategy.Stay) ] in
          let g, _ = Game.step g Trainer.dt in
          assert_equal ~msg 1 (List.length (World.carrying (Game.world g))))
        (List.init 40 Fun.id) );
    ( "Spawn.default_doors: a block in any of them forces the hunter into a detour"
    >:: fun _ ->
      List.iter
        (fun (d : Spawn.door) ->
          (* the hider 60 to one side of the door, the hunter 60 to the other *)
          let put (e : Entity.t) k =
            let x, y = if d.across_x then (d.x +. k, d.y) else (d.x, d.y +. k) in
            { e with pos = Vec2d.{ x = x -. (e.size /. 2.); y = y -. (e.size /. 2.) } }
          in
          let w = World.default in
          let w =
            World.with_entities w
              (List.map
                 (fun (e : Entity.t) ->
                   match e.role with Entity.Hider -> put e 60. | Entity.Hunter -> put e (-60.))
                 (World.entities w))
          in
          let sealed = World.with_blocks w
              [ Rect.{ pos = Vec2d.{ x = d.x -. 15.; y = d.y -. 15. }; w = 30.; h = 30. } ] in
          let msg = Printf.sprintf "door (%g, %g)" d.x d.y in
          assert_bool msg (Trainer.forced_detour sealed > Trainer.detour_scale))
        Spawn.default_doors );
    ( "Spawn.near_gap: the hider carries a block near a door, the hunter across it"
    >:: fun _ ->
      List.iter
        (fun seed ->
          let rng = Random.State.make [| seed |] in
          let w = Spawn.near_gap rng (spawn seed) in
          let h = List.hd (World.hiders w) and u = List.hd (World.hunters w) in
          let msg = string_of_int seed in
          let hb = Entity.hitbox h and ub = Entity.hitbox u in
          let solid = World.walls w @ World.blocks w in
          assert_bool msg (List.for_all (fun o -> not (Rect.overlaps o hb)) solid);
          assert_bool msg (List.for_all (fun o -> not (Rect.overlaps o ub)) solid);
          assert_bool msg (Vec2d.dist (center h) (center u) >= 100.);
          assert_equal ~msg 4 (List.length (World.blocks w));
          match World.carrying w with
          | [ { hider; block } ] ->
              assert_equal ~msg h.id hider;
              let b = Rect.center (List.nth (World.blocks w) block) in
              (* the block is within 45 of a door's center, across it *)
              assert_bool msg
                (List.exists
                   (fun (d : Spawn.door) -> Vec2d.dist b Vec2d.{ x = d.x; y = d.y } <= 46.)
                   Spawn.default_doors);
              (* and still carried after a step of holding Space *)
              let grab : (module Strategy.S) =
                (module struct let decide _ _ = Strategy.{ dir = Vec2d.zero; grab = true } end)
              in
              let g = Game.init ~time_limit:1. w [ grab; (module Strategy.Stay) ] in
              let g, _ = Game.step g Trainer.dt in
              assert_equal ~msg 1 (List.length (World.carrying (Game.world g)))
          | _ -> assert_failure (msg ^ ": the hider should carry one block"))
        (List.init 40 Fun.id) );
    ( "Spawn.near_gap: no doors or no blocks, no change" >:: fun _ ->
      let w = Spawn.randomize (Random.State.make [| 1 |]) World.classic in
      assert_equal (positions w) (positions (Spawn.near_gap (Random.State.make [| 1 |]) w));
      let w = Spawn.randomize (Random.State.make [| 1 |]) World.default in
      assert_equal (positions w) (positions (Spawn.near_gap ~doors:[] (Random.State.make [| 1 |]) w)) );
    ( "Trainer.play_ppo ~carry: holding a block pays the hider more" >:: fun _ ->
      (* a trained hider wired to keep holding the block it starts with (the
         trained one lets go at once) *)
      let ag =
        Ppo.encourage_holding (Option.get (Weights.load "../models/blocks-smooth.txt").hider)
      in
      let w = Spawn.near_gap (Random.State.make [| 5 |]) (spawn 5) in
      let total carry =
        let _, _, (ex : Trainer.experience) =
          Trainer.play_ppo ~carry (Random.State.make [| 9 |]) ~time_limit:0.5 ~hider:(Some ag)
            ~hunter:None w
        in
        (* the same moves both times: the returns differ only by the bonus *)
        Array.fold_left (fun acc (s : Ppo.sample) -> acc +. s.ret) 0. ex.hider
      in
      assert_bool "more with a carry bonus" (total 1. > total 0.) );
    ( "Spawn.near_block: no blocks, no change" >:: fun _ ->
      let w = Spawn.randomize (Random.State.make [| 1 |]) World.classic in
      assert_equal (positions w) (positions (Spawn.near_block (Random.State.make [| 1 |]) w)) );
    ( "Weights: repeat round-trips; repeat 1 is not written" >:: fun _ ->
      let ag = Ppo.init (Random.State.make [| 1 |]) in
      let file = Filename.temp_file "weights" ".txt" in
      Fun.protect
        ~finally:(fun () -> Sys.remove file)
        (fun () ->
          Weights.save file { seed = 3; repeat = 4; hider = Some ag; hunter = None };
          assert_equal ~printer:string_of_int 4 (Weights.load file).repeat;
          Weights.save file { seed = 3; repeat = 1; hider = Some ag; hunter = None };
          assert_equal 1 (Weights.load file).repeat;
          let ic = open_in file in
          let text = really_input_string ic (in_channel_length ic) in
          close_in ic;
          assert_bool "no repeat line"
            (not (List.exists (fun l -> String.starts_with ~prefix:"repeat" l)
                    (String.split_on_char '\n' text)))) );
    ( "Weights: saved models from before repeat load with repeat 1" >:: fun _ ->
      assert_equal 1 (Weights.load "../models/blocks-waypoint.txt").repeat );
    ( "Weights: repeat 0 is refused" >:: fun _ ->
      let file = Filename.temp_file "weights" ".txt" in
      Fun.protect
        ~finally:(fun () -> Sys.remove file)
        (fun () ->
          let oc = open_out file in
          output_string oc "seed 1\nrepeat 0\nend\n";
          close_out oc;
          match Weights.load file with
          | _ -> assert_failure "loaded"
          | exception Failure _ -> ()) );
  ]

(* ---------- Ppo V4: the way to the opponent ---------- *)

let v4_hunter () = Ppo.init ~version:Ppo.V4 (Random.State.make [| 6 |])
let hunter_of w = List.nth (World.entities w) 1

let fixed_samples18 ag =
  let rng = Random.State.make [| 14 |] in
  let f () = Random.State.float rng 1. -. 0.5 in
  Array.init 600 (fun _ ->
      let obs = Array.init 18 (fun i -> if i = 6 then Float.round (f () +. 0.5) else f ()) in
      let act, logp = Ppo.act rng ag obs in
      { Ppo.obs; act; logp; adv = 3. *. f (); ret = f () +. 0.5 })

let ppo_v4_tests =
  [
    ( "init V4: 18 inputs" >:: fun _ ->
      let ag = v4_hunter () in
      assert_equal Ppo.V4 (Ppo.version ag);
      assert_equal 2 (Array.length (Ppo.mean ag (Array.make 18 0.1))) );
    ( "waypoint with a clear line: straight at the opponent, straight distance" >:: fun _ ->
      let w = standoff World.classic (v 300. 50.) (v 50. 50.) in
      let d, dist = Ppo.waypoint w (hunter_of w) in
      assert_vec ~x:1. ~y:0. d;
      assert_equal ~cmp:feq ~printer:string_of_float (250. /. 400.) dist );
    ( "waypoint behind the middle wall: around it, path distance" >:: fun _ ->
      let w = standoff World.classic west east in
      let u = hunter_of w in
      let d, dist = Ppo.waypoint w u in
      assert_bool "has a vertical part" (Float.abs d.y > 0.3);
      assert_equal ~cmp:feq ~printer:string_of_float 1. (Vec2d.len d);
      let want = Option.get (Pathfind.distance (Pathfind.for_entity w u) ~from:east ~to_:west) in
      assert_equal ~cmp:feq ~printer:string_of_float (want /. 400.) dist );
    ( "waypoint for a hider points along the path to the hunter" >:: fun _ ->
      let w = standoff World.classic west east in
      let d, _ = Ppo.waypoint w (List.hd (World.entities w)) in
      assert_bool "vertical" (Float.abs d.y > 0.3) );
    ( "waypoint with no opponent alive is zero" >:: fun _ ->
      let w = standoff World.classic west east in
      let w = World.with_entities w (List.map (fun (e : Entity.t) -> if e.role = Hider then dead e else e) (World.entities w)) in
      let d, dist = Ppo.waypoint w (hunter_of w) in
      assert_vec ~x:0. ~y:0. d;
      assert_equal ~cmp:feq 0. dist );
    ( "observe_v4 is observe_v3 then the waypoint" >:: fun _ ->
      let w = spawn 4 in
      let u = hunter_of w in
      let o = Ppo.observe_v4 w u and d, dist = Ppo.waypoint w u in
      assert_equal 18 (Array.length o);
      assert_floats (Ppo.observe_v3 w u) (Array.sub o 0 15);
      assert_floats [| d.x; d.y; dist |] (Array.sub o 15 3);
      assert_equal 18 (Array.length (Ppo.observation (v4_hunter ()) w u)) );
    ( "obs_signs of 18: the waypoint is an x, y pair, its distance unchanged" >:: fun _ ->
      assert_floats [| -1.; 1.; 1. |] (Array.sub (Ppo.obs_signs (-1., 1.) 18) 15 3);
      assert_floats [| 1.; -1.; 1. |] (Array.sub (Ppo.obs_signs (1., -1.) 18) 15 3);
      assert_floats (Ppo.obs_signs (-1., -1.) 15) (Array.sub (Ppo.obs_signs (-1., -1.) 18) 0 15) );
    ( "observe_v4 of a mirrored world: distance always, direction on a clear line" >:: fun _ ->
      (* when two ways around a wall are equally short, the path search may
         pick a different one in the mirror, so only compare the direction
         when the opponent is in plain sight *)
      for_all_spawns (fun seed w ->
          List.iter
            (fun g ->
              let w' = mirror_world g w in
              List.iter2
                (fun (e : Entity.t) e' ->
                  let o = Ppo.flip_obs g (Ppo.observe_v4 w e) and o' = Ppo.observe_v4 w' e' in
                  let msg = string_of_int seed in
                  assert_equal ~msg ~cmp:feq ~printer:string_of_float o.(17) o'.(17);
                  let other = List.find (fun (x : Entity.t) -> x.role <> e.role) (World.entities w) in
                  if Pathfind.clear (Pathfind.for_entity w e) (center e) (center other) then
                    assert_equal ~msg ~cmp:float_arrays_eq ~printer:float_array_printer
                      (Array.sub o 15 2) (Array.sub o' 15 2))
                (World.entities w) (World.entities w'))
            Ppo.flips) );
    ( "upgrade V3 to V4 plays and values exactly like the V3 agent" >:: fun _ ->
      let old = v3_hider () in
      let up = Ppo.upgrade ~target:Ppo.V4 (Random.State.make [| 9 |]) old in
      assert_equal Ppo.V4 (Ppo.version up);
      assert_bool "still grabs" (Ppo.grabs up);
      List.iter
        (fun seed ->
          let w = spawn seed in
          let e = List.hd (World.entities w) in
          assert_floats (Ppo.mean old (Ppo.observe_v3 w e)) (Ppo.mean up (Ppo.observe_v4 w e));
          assert_equal ~cmp:feq ~printer:string_of_float
            (Ppo.value old (Ppo.observe_v3 w e))
            (Ppo.value up (Ppo.observe_v4 w e)))
        (List.init 20 Fun.id) );
    ( "a V4 agent saves and loads back the same" >:: fun _ ->
      with_temp (fun file ->
          let ag = v4_hunter () in
          Weights.save file { seed = 1; repeat = 1; hider = None; hunter = Some ag };
          let back = Option.get (Weights.load file).hunter in
          assert_equal Ppo.V4 (Ppo.version back);
          let o = Array.init 18 (fun i -> 0.05 *. float i) in
          assert_floats (Ppo.mean ag o) (Ppo.mean back o)) );
    torch "V4: PyTorch losses and asymmetry match the OCaml ones" (fun b ->
      let ag = Ppo.init ~version:Ppo.V4 ~grab:true (Random.State.make [| 5 |]) in
      let s = fixed_samples18 ag in
      let l = Ppo.update b (Random.State.make [| 3 |]) (Ppo.learner ag) s in
      let (p, v), (sp, sv) = Ppo.torch_losses b l s in
      let p', v' = Ppo.losses l s and sp', sv' = Ppo.symmetry_loss l s in
      List.iter
        (fun (name, want, got) -> assert_equal ~msg:name ~cmp:feq ~printer:string_of_float want got)
        [ ("policy", p', p); ("value", v', v); ("policy asym", sp', sp); ("value asym", sv', sv) ] );
  ]

let suite =
  "hideseek" >::: [ "smooth" >::: smooth_tests; "pathfind" >::: pathfind_tests; "ppo_v4" >::: ppo_v4_tests; "path_shaping" >::: path_shaping_tests; "chase" >::: chase_tests; "ppo_v3" >::: ppo_v3_tests; "rules" >::: rules_tests; "vec2d" >::: vec2d_tests; "rect" >::: rect_tests; "physics" >::: physics_tests; "game" >::: game_tests;
    "shift" >::: shift_tests; "blocks" >::: block_tests; "maps" >::: map_tests;
    "block_spawn" >::: block_spawn_tests; "grab_keys" >::: grab_key_tests;
    "render_blocks" >::: render_block_tests; "widen" >::: widen_tests;
    "ppo_v2" >::: ppo_v2_tests; "trainer_v2" >::: trainer_v2_tests;
    "timer" >::: timer_tests; "display" >::: display_tests;
    "world" >::: world_tests; "strategy" >::: strategy_tests;
    "spawn" >::: spawn_tests; "trainer" >::: trainer_tests;
    "greedy_strategy" >::: greedy_strategy_tests;
    "user_input_strategy" >::: user_input_strategy_tests;
    "mlp" >::: mlp_tests; "ppo" >::: ppo_tests;
    "trainer_ppo" >::: trainer_ppo_tests;
    "weights" >::: weights_tests; "speed" >::: speed_tests;
    "jitter" >::: jitter_tests; "menu" >::: menu_tests; "opponent_name" >::: opponent_name_tests;
    "start" >::: start_tests; "ui" >::: ui_tests; "chip" >::: chip_tests; "over" >::: over_tests ]

let () = run_test_tt_main suite
