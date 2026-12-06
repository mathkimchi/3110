open Hideseek
let center e = Rect.center (Entity.hitbox e)
let report file =
  let model = Weights.load file in
  let hag = Option.get model.hider and ag = Option.get model.hunter in
  let rng = Random.State.make [| 7 |] in
  let sampled a : (module Strategy.S) = (module struct let decide w e = Ppo.to_action (fst (Ppo.act rng a (Ppo.observation a w e))) end) in
  let stuck = ref 0 and steps = ref 0 and pushing = ref 0 and clear = ref 0 and corner = ref 0 and toward_wall = ref 0 in
  let cells = Hashtbl.create 16 in
  for _ = 1 to 60 do
    let w = Rules.apply Rules.current (Spawn.randomize rng World.default) in
    let g = Game.init ~time_limit:100. w [ sampled hag; sampled ag ] in
    let hist = Queue.create () in
    ignore (Trainer.play ~on_step:(fun g _ ->
      let w = Game.world g in
      let u = List.nth (World.entities w) 1 and h = List.hd (World.entities w) in
      Queue.push u.pos hist; if Queue.length hist > 20 then ignore (Queue.pop hist);
      if h.alive then begin
        incr steps;
        if Queue.length hist = 20 && Vec2d.dist (Queue.peek hist) u.pos < 3. then begin
          incr stuck;
          let c = center u in
          let m = Ppo.mean ag (Ppo.observation ag w u) in
          let d = Vec2d.{ x = m.(0); y = m.(1) } in
          if Vec2d.len d > 0.5 then incr pushing;
          if Pathfind.clear (Pathfind.for_entity w u) c (center h) then incr clear;
          let near v lo hi = v -. lo < 25. || hi -. v < 25. in
          if near c.x 20. 380. && near c.y 20. 380. then incr corner;
          (* would its mean move go through a wall? *)
          let r = Ppo.rays w u in
          let i = (int_of_float (Float.round (atan2 (-. d.y) d.x /. (Float.pi /. 4.))) + 8) mod 8 in
          if Vec2d.len d > 0.5 && r.(i) *. 400. < 15. then incr toward_wall;
          let key = (int_of_float (c.x /. 50.), int_of_float (c.y /. 50.)) in
          Hashtbl.replace cells key (1 + Option.value ~default:0 (Hashtbl.find_opt cells key))
        end
      end) g)
  done;
  let pct a b = 100. *. float a /. float (max 1 b) in
  Printf.printf "%s: hunter stuck (moved <3 units in 1 s) on %.0f%% of %d steps\n  of those: in a corner %.0f%% | pushing (mean move >0.5) %.0f%% | pushing straight into a wall %.0f%% | clear line to hider %.0f%%\n  where (50-unit cells, x,y: count):"
    (Filename.basename file) (pct !stuck !steps) !steps (pct !corner !stuck) (pct !pushing !stuck) (pct !toward_wall !stuck) (pct !clear !stuck);
  let l = List.sort (fun (_, a) (_, b) -> compare b a) (List.of_seq (Hashtbl.to_seq cells)) in
  List.iteri (fun i ((x, y), n) -> if i < 8 then Printf.printf " (%d-%d,%d-%d):%d" (x*50) (x*50+50) (y*50) (y*50+50) n) l;
  print_newline ()
let () = Array.iteri (fun i f -> if i > 0 then report f) Sys.argv
