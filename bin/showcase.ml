(* The showcase on its own, without the game: see [Hideseek.Showcase].
   M (back to the menu) closes it too, as there is no menu here. *)
let () =
  Raylib.set_config_flags Raylib.ConfigFlags.window_resizable;
  Raylib.init_window 662 540 "hideseek: how it evolved";
  Raylib.set_target_fps 60;
  Raylib.set_exit_key Raylib.Key.Q;
  let sprites = Hideseek.Display.load_sprites () in
  ignore (Hideseek.Showcase.run sprites : bool);
  Hideseek.Display.unload_sprites sprites;
  Raylib.close_window ()
