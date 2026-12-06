(** The menu the game shows before a round: the side you play, the AI you
    play against, the map and the time limit. *)

type map =
  | Auto  (** classic for a model from before blocks, otherwise blocks *)
  | Blocks
  | Classic

type choices = {
  play_hunter : bool;  (** you play the hunter; otherwise the hider *)
  ai : string option;  (** the model file to play against; [None]: greedy *)
  map : map;
  time : float;  (** seconds the hider must survive; positive *)
}

val classic : choices -> Weights.t option -> bool
(** [classic c model] is whether [c] plays on [World.classic] rather than
    [World.default] when the opponent is [model]. *)

val run : Display.sprites -> choices -> (choices * Weights.t option) option
(** [run sprites start] shows the menu, with [start] selected, until the
    player clicks Start or presses Enter, and is then the chosen choices and
    the loaded model of their [ai]. It lists the greedy AI and every
    [models/*.txt] (and [start.ai]), marking models from before blocks
    "(classic)"; a model that cannot be loaded cannot be picked and shows
    its error instead. [None] if the window is closed first.
    Requires: the Raylib window is open. *)
