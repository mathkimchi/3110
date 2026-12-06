(** Headless rounds for the training binary: play games without a window and
    count who wins. *)

val dt : float
(** The fixed step every training round uses: [1. /. 20.] seconds. *)

val play : ?on_step:(Game.t -> Game.outcome -> unit) -> Game.t -> Game.outcome * float
(** [play g] steps [g] by [dt] until the outcome is not [Ongoing], and is that
    outcome with how many game seconds passed. Never [Ongoing]. After every
    step, [on_step g o] (default: does nothing) is called with the game and
    outcome after that step. *)

type tally
(** How many rounds each side has won so far. *)

val empty : tally
(** No rounds played. *)

val record : tally -> Game.outcome -> tally
(** [record t o] is [t] with one more win for the side [o] names.
    Raises [Invalid_argument] if [o] is [Ongoing]. *)

val rounds : tally -> int
(** [rounds t] is how many rounds [t] has recorded. *)

val hider_wins : tally -> int
val hunter_wins : tally -> int

val hider_rate : tally -> float
(** [hider_rate t] is the fraction of rounds in [t] the hiders won, in
    [0., 1.]; [0.] if there are no rounds. *)

val hunter_rate : tally -> float
(** [hunter_rate t] is the fraction of rounds in [t] the hunters won, in
    [0., 1.]; [0.] if there are no rounds. *)

(** {2 PPO rounds} *)

val survival_reward : Entity.role -> float
(** [survival_reward r] is what side [r] earns for a step the hider lives
    through: [1. -. Ppo.gamma ~dt] for [Hider] and its negative for
    [Hunter], so a hider's return is [1 - gamma^n] after surviving [n] more
    steps. *)

val shielded : World.t -> bool
(** [shielded w] is whether some block of [w], carried or not, lies across
    the straight line from the center of the first living hider of [w] to
    the center of some living hunter (crossing its inside, not just
    touching its edge). [false] if no hider is alive. *)

val path_shaping_coef : float
(** [0.5], the suggested [play_ppo ~path_shaping]. The shaping a hunter
    earns over a round adds up to about [path_shaping] times how many arena
    widths closer along the path it got, so at [0.5] it stays within about
    half the range of its survival return: it guides without taking over. *)

val path_potential : World.t -> float
(** [path_potential w] is minus how far the first living hunter of [w] is
    from the first living hider going around walls and blocks
    ([Pathfind.distance] on [Pathfind.for_entity w hunter], or the straight
    distance if there is no path), divided by [Ppo.arena]; [0.] if either
    side has no one alive. Closer along the path is higher. *)

type experience = { hider : Ppo.sample array; hunter : Ppo.sample array }
(** The steps each PPO side took in a round, in order, with advantages and
    returns from [Ppo.gae ~gamma:(Ppo.gamma ~dt) ~lambda:(Ppo.lambda ~dt)]. A side
    played by [Greedy_strategy] has no samples. *)

val play_ppo :
  ?on_step:(Game.t -> Game.outcome -> unit) ->
  ?shield:float ->
  ?jitter:float ->
  ?path_shaping:float ->
  ?rules:Rules.t ->
  Random.State.t ->
  time_limit:float ->
  hider:Ppo.agent option ->
  hunter:Ppo.agent option ->
  World.t ->
  Game.outcome * float * experience
(** [play_ppo rng ~time_limit ~hider ~hunter w] plays one round on [w] like
    [play], with [Game.init ~rules] (default [Rules.current]; speeds are
    [w]'s own). The hider is driven by agent [hider] (sampling its moves with
    [rng]) or, if [None], by [Greedy_strategy]; likewise the hunter. Each
    step a PPO side moves in earns it [survival_reward] if the hider is
    still alive after it, times [1. +. shield] if the world after it is
    [shielded] ([shield] defaults to [0.]: no bonus; the hunter loses what
    the hider gains from survival and shielding). If [jitter] (default
    [0.]: off) is positive, each PPO side also loses
    [jitter_penalty ~coef:jitter] of its last three moves on every step it
    decides in, the catching step included. If [path_shaping] (default
    [0.]: off) is positive, on each step a PPO side decides in the hunter
    also earns [path_shaping *. (gamma *. p' -. p)] and the hider loses it,
    where [p] and [p'] are [path_potential] of the world before and after
    the step and [gamma = Ppo.gamma ~dt]: potential-based shaping, which
    rewards getting closer along the path without changing which strategy
    is best. A catch ends the round with zero
    bootstrap value; running out of time bootstraps them from that side's value of the
    final world (see [Ppo.gae]). Is [(outcome, seconds, experience)].
    After every step, [on_step g o] (default: does nothing) is called with
    the game and outcome after that step, e.g. to draw it.
    Raises [Invalid_argument] if [w] does not have exactly one hider and one
    hunter, or if [time_limit <= 0.]. *)

val check_files :
  hider_ppo:bool -> hunter_ppo:bool -> out:string option -> input:string option -> unit
(** [check_files ~hider_ppo ~hunter_ppo ~out ~input] checks the training
    options: saving to [out] or loading from [input] needs at least one PPO
    side. Raises [Invalid_argument] if neither side is PPO but [out] or
    [input] is given. *)

(** {2 Window speed} *)

val speeds : float list
(** The speeds [>] and [<] step through in the training window, slowest
    first: [1.], [5.], [20.] and [infinity] game seconds per real second. *)

val faster : float -> float
(** [faster s] is the slowest of [speeds] above [s], or [s] if there is
    none. *)

val slower : float -> float
(** [slower s] is the fastest of [speeds] below [s], or [s] if there is
    none. *)

val jitter_coef : float
(** [0.05], the suggested [play_ppo ~jitter] and the default [coef] of
    [jitter_penalty]. *)

val jitter_penalty :
  ?coef:float ->
  older:float array ->
  previous:float array ->
  current:float array ->
  unit ->
  float
(** [jitter_penalty ~coef ~older ~previous ~current ()] is the penalty for
    changing direction on both of the last two moves: [coef] (default
    [jitter_coef]) times the survival reward per step, times how sharp the
    smaller of the two turns is, from [0.] (no turn) to [1.] (a reversal).
    Only the direction of each move counts, not its length.
    Requires: each action has at least two entries; only the first two (the
    move) are used. *)

(** {2 Watching rounds} *)

type watch
(** Counts, over the rounds it watched, how many steps passed, how many of
    them ended with some hider carrying a block, how many ended [shielded],
    and how many grabs there
    were (steps where some hider carries a block after a step where none
    did). *)

val watch : unit -> watch
(** [watch ()] has watched nothing yet. *)

val start_round : watch -> unit
(** [start_round w] tells [w] a new round starts: call it before the first
    step of each round. *)

val count_step : watch -> Game.t -> Game.outcome -> unit
(** [count_step w g o] counts the step that left the game at [g]; usable as
    [on_step]. *)

val carry_rate : watch -> float
(** [carry_rate w] is the fraction of watched steps that ended with some
    hider carrying a block; [0.] if none were watched. *)

val shield_rate : watch -> float
(** [shield_rate w] is the fraction of watched steps that ended [shielded];
    [0.] if none were watched. *)

val grabs_per_round : watch -> float
(** [grabs_per_round w] is the number of grabs per watched round; [0.] if
    none were watched. *)

val best_player : Ppo.agent -> (module Strategy.S)
(** [best_player ag] plays the way [ag] thinks is best: [Ppo.best_action]
    of what it sees, without exploration noise. *)
