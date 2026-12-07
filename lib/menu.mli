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

type result =
  | Play of choices * Weights.t option
      (** play a round with these choices against the loaded model of their
          [ai] *)
  | Showcase of choices
      (** watch the showcase of how the AI learned (see [Showcase]), then
          come back to the menu with these choices *)

val opponent_name : string option -> string
(** [opponent_name ai] is what the menu and the STATS panel call the
    opponent [ai] (see [choices.ai]): ["Greedy (no training)"] for [None];
    for a model we ship, its level, from ["Lv 1: First AI (classic)"] (the
    oldest and least trained) to ["Lv 5: Smartest (newest)"]; and for any
    other model file, its name without its folder or extension. *)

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

val run : Display.sprites -> choices -> result option
(** [run sprites start] shows the menu, the game setup popup of [sprites]
    with [start] selected, until the player clicks start or presses Enter,
    and is then [Play] with the chosen choices and the loaded model of
    their [ai]; or until they click "Watch the AI learn" or press W, and is
    then [Showcase] with the choices so far.
    Clicking a side tile or pressing A (cactus) or D (camel) picks the side;
    clicking a chip picks that opponent, map or time. H shows or hides the
    help, which covers the menu while it shows. It lists the greedy AI, then
    every [models/*.txt] by [opponent_name]: the ones we ship from the least
    to the most trained, then any others in name order (and [start.ai]),
    marking other models from before blocks "(classic)"; a model that cannot be loaded cannot be picked and shows
    its error instead. [None] if the window is closed first.
    Requires: the Raylib window is open. *)
