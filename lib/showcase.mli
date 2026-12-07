(** How the game and its AI evolved: plays our saved models one after
    another, in the order we made them, each on its map and under the rules
    it trained with, with a caption saying what changed. *)

val run : Display.sprites -> bool
(** [run s] plays the showcase in the open window with the sprites of [s]:
    each stage whose model file exists and loads, 3 rounds each before
    moving on (A stays on a stage). Right/N and Left/P or the numbered
    buttons change stage, R starts a new round, 1-4, < and > or the speed
    buttons set the speed. It is [true] if the player pressed M to go back
    to the menu (or no model could be loaded, after printing why), and
    [false] if the window was closed (or Q pressed, the exit key).
    Requires: the Raylib window is open. *)
