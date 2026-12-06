open Hideseek
let center e = Rect.center (Entity.hitbox e)
let dot (a : Vec2d.t) (b : Vec2d.t) = (a.x *. b.x) +. (a.y *. b.y)
let report file =
  let model = Weights.load file in
  let ag = Option.get model.hunter in
  let rng = Random.State.make [| 7 |] in
  let n = ref 0 and moved = ref 0. and slow = ref 0 in
  let vis = ref 0 and vis_ok = ref 0 and hid = ref 0 and hid_ok = ref 0 and near = ref 0 and near_slow = ref 0 in
  let caught = ref 0 in
  for _ = 1 to 40 do
    let w = Rules.apply Rules.current (Spawn.randomize rng World.default) in
    let g = Game.init ~time_limit:100. w [ Trainer.best_player (Option.get model.hider); Trainer.best_player ag ] in
    let prev = ref (Game.world g) in
    let o, _ = Trainer.play ~on_step:(fun g _ ->
      let w0 = !prev and w1 = Game.world g in
      prev := w1;
      let u = List.nth (World.entities w0) 1 and h = List.hd (World.entities w0) in
      if h.alive then begin
        let u1 = List.nth (World.entities w1) 1 in
        let m = Ppo.mean ag (Ppo.observation ag w0 u) in
        let d = Vec2d.{ x = m.(0); y = m.(1) } in
        let l = Vec2d.len d in
        incr n; moved := !moved +. Vec2d.dist u.pos u1.pos /. (u.speed *. Trainer.dt);
        if l < 0.5 then incr slow;
        let cosine t = if l = 0. then 0. else dot d t /. l in
        if Vec2d.dist (center u) (center h) < 80. then (incr near; if l < 0.5 then incr near_slow);
        if Pathfind.clear (Pathfind.for_entity w0 u) (center u) (center h) then (
          incr vis; if cosine (Vec2d.normalize (Vec2d.sub (center h) (center u))) > 0.7 then incr vis_ok)
        else (incr hid; if cosine (Chase_strategy.direction w0 u) > 0.7 then incr hid_ok)
      end) g in
    if o = Game.Hunters_win then incr caught
  done;
  let pct a b = 100. *. float a /. float (max 1 b) in
  Printf.printf "%s: hunter caught %d/40, %d steps | speed %.0f%% | asks slow %.0f%% | clear line: heads at hider %.0f%% of %d | blocked: follows path %.0f%% of %d | near hider slow %.0f%%\n"
    (Filename.basename file) !caught !n (100. *. !moved /. float !n) (pct !slow !n) (pct !vis_ok !vis) !vis (pct !hid_ok !hid) !hid (pct !near_slow !near)
let () = Array.iteri (fun i f -> if i > 0 then report f) Sys.argv
