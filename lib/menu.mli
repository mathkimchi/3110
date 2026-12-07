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

val draw_help : Display.sprites -> unit
(** [draw_help s] draws the help picture of [s] (see
    [Display.popup_picture]) over the whole canvas, with its top-left corner
    at the canvas's top-left corner. If [s] has no help picture, it fades
    the game box and writes how to play and the keys over it instead. In
    the canvas pixels of [Display.draw]'s [extra].
    Requires: the Raylib window is open and drawing. *)

val run : Display.sprites -> choices -> (choices * Weights.t option) option
(** [run sprites start] shows the menu, the game setup popup of [sprites]
    with [start] selected, until the player clicks start or presses Enter,
    and is then the chosen choices and the loaded model of their [ai].
    Clicking a side tile or pressing A (cactus) or D (camel) picks the side;
    clicking a chip picks that opponent, map or time. H shows or hides the
    help, which covers the menu while it shows. It lists the greedy AI and every
    [models/*.txt] (and [start.ai]), marking models from before blocks
    "(classic)"; a model that cannot be loaded cannot be picked and shows
    its error instead. [None] if the window is closed first.
    Requires: the Raylib window is open. *)
