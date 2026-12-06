(** Entity behaviours. Each strategy is a module matching [S], so different
    controllers (AIs or the keyboard, see [User_input_strategy]) can be
    swapped in without changing [Game]. *)

type action = { dir : Vec2d.t; grab : bool }
(** What an entity wants to do this step: move in direction [dir], at full
    speed if [dir] has length 1 or more and proportionally slower if it is
    shorter (see [Physics.displacement]), and, if [grab], hold on to a block (see
    [Game.step]). Only hiders can grab; [Game] ignores [grab] for hunters. *)

val move : Vec2d.t -> action
(** [move dir] is [{ dir; grab = false }]. *)

module type S = sig
  val decide : World.t -> Entity.t -> action
  (** [decide w e] is what entity [e] wants to do in world [w]. *)
end

module Stay : S
(** Never moves and never grabs. Placeholder. *)
