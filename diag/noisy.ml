open Hideseek
let () =
  Array.iteri (fun i file -> if i > 0 then begin
    let model = Weights.load file in
    let rng = Random.State.make [| 1 |] in
    let sampled a : (module Strategy.S) = (module struct let decide w e = Ppo.to_action (fst (Ppo.act rng a (Ppo.observation a w e))) end) in
    let hider_wins = ref 0 and secs = ref 0. in
    for _ = 1 to 100 do
      let w = Rules.apply Rules.current (Spawn.randomize rng World.default) in
      let g = Game.init ~time_limit:100. w [ sampled (Option.get model.hider); sampled (Option.get model.hunter) ] in
      let o, s = Trainer.play g in
      if o = Game.Hiders_win then incr hider_wins; secs := !secs +. s
    done;
    Printf.printf "%s (with noise): hider wins %d/100, average survival %.1f s\n%!" (Filename.basename file) !hider_wins (!secs /. 100.)
  end) Sys.argv
