(** The file the training binary saves trained agents to ([--out]) and
    starts from ([--in]). *)

type t = {
  seed : int;  (** the seed of the run that saved the file *)
  repeat : int;
      (** how many [Trainer.dt] steps each decision of the networks lasts
          (see [Trainer.repeat]); [1] for files saved before it was *)
  hider : Ppo.agent option;  (** [None] if the hider was not PPO *)
  hunter : Ppo.agent option;  (** [None] if the hunter was not PPO *)
}

val save : string -> t -> unit
(** [save file w] writes [w] to [file] as text, replacing it. The repeat is
    only written if it is not [1], so such files look as they did before
    it existed. *)

val load : string -> t
(** [load file] reads back a file written by [save]; a file without a
    repeat has [repeat = 1].
    Raises [Sys_error] if [file] cannot be opened, and [Failure] if it is not
    a weights file or its repeat is below [1]. *)
