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

val forced_detour : World.t -> float
(** [forced_detour w] is how much further the first living hunter of [w]
    has to go to reach the first living hider because of the blocks:
    [Pathfind.distance] to it on [Pathfind.for_entity w hunter] minus the
    same on [w] without blocks (walls only), at least [0.]; [infinity] if
    the blocks cut it off completely; [0.] if either side has no one alive
    or even the walls cut it off. *)

val detour_scale : float
(** [100.], the forced detour [play_ppo ~detour] pays in full. *)

type experience = { hider : Ppo.sample array; hunter : Ppo.sample array }
(** The steps each PPO side took in a round, in order, with advantages and
    returns from [Ppo.gae ~gamma:(Ppo.gamma ~dt) ~lambda:(Ppo.lambda ~dt)]. A side
    played by [Greedy_strategy] has no samples. *)

val play_ppo :
  ?on_step:(Game.t -> Game.outcome -> unit) ->
  ?shield:float ->
  ?detour:float ->
  ?carry:float ->
  ?jitter:float ->
  ?path_shaping:float ->
  ?repeat:int ->
  ?noise_halflife:float ->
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
    the hider gains from survival and shielding). Likewise [detour]
    (default [0.]: none) adds [detour *. min 1 (forced_detour w /. detour_scale)]
    to that factor for the world [w] after the step: the hider is paid for
    the detours its blocks force on the hunter, in full from a detour of
    [detour_scale] or a hunter cut off. And [carry] (default [0.]: none)
    adds [carry] to it when a hider is carrying a block after the step, so
    the hider is paid for holding one. If [jitter] (default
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

    With [repeat] (default [1]) above 1, each PPO side only decides every
    [repeat] steps and keeps moving the same way in between (see
    [repeat]): it has one sample per decision, and each decision earns what
    its steps earned, the [j]th step after it discounted by
    [Ppo.gamma ~dt] to the [j]; the path shaping is paid once per decision,
    [path_shaping *. (gamma^n *. p' -. p)] over its [n] steps. Advantages
    and returns then use [Ppo.gamma] and [Ppo.lambda] at
    [~dt:(dt *. float repeat)]. With [repeat = 1] this is exactly the
    above.

    If [noise_halflife] (default [0.]: off) is positive, each side's
    exploration noise carries over from one decision to the next
    ([Ppo.next_noise] with [Ppo.noise_rho ~halflife:noise_halflife] at
    [~dt:(dt *. float repeat)]), so exploring sweeps instead of shaking;
    the samples' log probabilities are still each move's own Gaussian
    density. With it off, [rng] is used exactly as before it existed.
    Raises [Invalid_argument] if [w] does not have exactly one hider and one
    hunter, if [repeat < 1], or if [time_limit <= 0.]. *)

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

val watch : ?detours:bool -> unit -> watch
(** [watch ()] has watched nothing yet. With [~detours:true] (default
    [false]) it also measures [forced_detour] after every step, which finds
    two paths a step. *)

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

val detour_rate : watch -> float
(** [detour_rate w] is the fraction of watched steps after which the blocks
    forced the hunter into a detour ([forced_detour]) of more than half a
    [Pathfind.default_cell] without cutting it off; [0.] if none were
    watched or [w] does not measure detours. *)

val cut_off_rate : watch -> float
(** [cut_off_rate w] is the fraction of watched steps after which the
    blocks cut the hunter off from the hider completely; [0.] as for
    [detour_rate]. *)

val average_detour : watch -> float
(** [average_detour w] is the average forced detour, in world units, over
    the steps [detour_rate] counts; [0.] if there were none. *)

val best_player : Ppo.agent -> (module Strategy.S)
(** [best_player ag] plays the way [ag] thinks is best: [Ppo.best_action]
    of what it sees, without exploration noise. *)

val noisy_player :
  ?scale:float -> ?rho:float -> Random.State.t -> Ppo.agent -> (module Strategy.S)
(** [noisy_player ~scale ~rho rng ag] plays like [ag] does in training, but
    with [scale] (default [1.]) times its exploration noise on the move:
    each decision's noise is [Ppo.next_noise rng ~rho] of that entity's
    previous noise ([rho] defaults to [0.]: fresh each time), and the grab
    is drawn as in [Ppo.act_with]. [scale = 0.] plays the mean move (with a
    random grab); with the defaults it draws from [rng] exactly as
    [Ppo.act] does. Remembers each entity's noise by id. *)

val repeat : every:int -> (module Strategy.S) -> (module Strategy.S)
(** [repeat ~every s] asks [s] for a move only on every [every]th call for
    the same entity (by id), starting with the first, and gives back that
    move on the calls in between: with steps of [dt], it decides every
    [every *. dt] seconds as [play_ppo ~repeat:every] does. [every = 1] is
    [s]. It keeps counting across rounds, so a new round may start with up
    to [every - 1] steps of the old round's move.
    Raises [Invalid_argument] if [every < 1]. *)
