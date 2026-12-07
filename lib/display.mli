(** What the game window shows: [render] is the text, [draw] draws a frame. *)

val render : Game.t -> Game.outcome -> string
(** [render g o] lists each entity's role, id and coordinates (and
    "carrying block i" if it carries block [i]), then the
    seconds left in [g] (one decimal), then the outcome [o], one item per
    line. *)

type sprites
(** The camel, cactus, movable wall, immovable wall and overlay pictures.
    AF: each picture is either loaded or absent. Missing entity and wall
    pictures are replaced by colored rectangles.
    RI: every picture was loaded after the window opened. *)

val load_sprites : unit -> sprites
(** [load_sprites ()] loads [assets/camel.png], [assets/cactus.png],
    [assets/overlay.png], [assets/movable_wall.png], and
    [assets/immovable_wall.png], skipping any file that does not exist.
    Requires: the Raylib window is open. *)

val unload_sprites : sprites -> unit
(** [unload_sprites s] frees the pictures in [s].
    Requires: the Raylib window is still open. *)

val draw : ?extra:(unit -> unit) -> sprites -> Game.t -> Game.outcome -> unit
(** [draw s g o] draws one frame showing [g], including the immovable walls,
    movable walls, entities, and game statistics. Interior walls use repeated
    immovable wall art, while movable walls use cactus artwork and show a green
    line when being carried. Missing world assets use colored rectangles.
    [extra ()] draws additional content in canvas coordinates.
    Requires: the Raylib window is open. *)

val to_canvas : Raylib.Vector2.t -> Raylib.Vector2.t
(** [to_canvas p] is window point [p] (e.g. the mouse position) in the canvas
    pixels [draw] uses for [extra].
    Requires: the Raylib window is open. *)
