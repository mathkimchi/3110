(** Proximal Policy Optimization for one side of the game: a policy network
    that picks a direction (and, for a hider on the block map, whether to
    grab) and a value network that guesses how good a position is. Agents
    come in two versions, told apart by their input width: V1 (the original
    game) sees 4 numbers and has policy 4-5-5-2 and value 4-16-16-16-1; V2
    (the block map) sees 7 and has policy 7-16-16-2, or 7-16-16-3 for a side
    that grabs, and value 7-16-16-16-1. V3 also senses the walls and blocks
    around it with 8 rays and sees 15: policy 15-32-32-2 (or -3) and value
    15-32-32-32-1. V4 also sees which way the shortest path to its opponent
    starts and how long it is, 18 in all: policy 18-32-32-2 (or -3) and
    value 18-32-32-32-1.

    Rollouts run the networks forward in OCaml ([Mlp.forward]); the
    training step (backprop and Adam) runs in PyTorch through
    [Torch_backend].

    Hyperparameters: discount halflife 20 s, GAE lambda halflife 5 s,
    clip 0.2, Adam with learning rate 3e-3, 4 epochs of minibatches of 256
    per update, symmetry penalty weight 1. *)

val arena : float
(** [400.], the size of [World.default]; positions are measured from the
    middle of the arena and divided by it so the networks see numbers in
    [-0.5, 0.5]. *)

val halflife : float
(** [20.], the discount halflife in game seconds. *)

val gamma : dt:float -> float
(** [gamma ~dt] is [0.5 ** (dt /. halflife)], the per-step discount to pass
    to [gae] for steps [dt] game seconds apart, so a reward [halflife]
    seconds ahead counts half whatever [dt] is. *)

val lambda_halflife : float
(** [5.], the GAE lambda halflife in game seconds. *)

val lambda : dt:float -> float
(** [lambda ~dt] is [0.5 ** (dt /. lambda_halflife)], the GAE lambda to pass
    to [gae] for steps [dt] game seconds apart. *)

val symmetry_coef : float
(** [1.], the weight of the symmetry penalty [update] adds to each loss
    (see [symmetry_loss]). *)

(** {2 Symmetry}

    The map looks the same mirrored left-right or top-bottom, and
    observations are measured from its middle, so mirroring a position
    negates some coordinates. *)

val flips : (float * float) list
(** [flips] is the three mirrorings other than doing nothing, as the signs
    [(sx, sy)] they multiply x and y by: [(-1., 1.)] (left-right),
    [(1., -1.)] (top-bottom) and [(-1., -1.)] (both). *)

val flip_obs : float * float -> float array -> float array
(** [flip_obs (sx, sy) o] is observation [o] (see [observe] and
    [observe_v2]) of the mirrored position: every x coordinate times [sx],
    every y coordinate times [sy], and the holding flag unchanged. The wall
    sensors of [observe_v3] are each multiplied by [1], [sx], [sy] or
    [sx *. sy] (see [ray_features]). The waypoint direction of [observe_v4]
    is an x, y pair and its path distance does not change. *)

val obs_signs : float * float -> int -> float array
(** [obs_signs g n] is what [flip_obs g] multiplies each entry of an
    observation of length [n] by. *)

val flip_act : float * float -> float array -> float array
(** [flip_act (sx, sy) a] is action (or policy output) [a] mirrored: its
    first entry times [sx], its second times [sy], and a third (the grab)
    unchanged. *)

type agent
(** A policy network, a value network and a log standard deviation per
    direction component.
    AF: in a state with observation [o], let [out = Mlp.forward policy o].
    The agent moves in direction [(a0, a1)] drawn from a Gaussian with mean
    [(out.(0), out.(1))] and standard deviation [exp log_std] (independent
    per component); if [out] has a third entry, it also grabs ([a2 = 1.])
    with probability [sigmoid out.(2)]. It expects a return of
    [Mlp.forward value o].
    RI: policy widths are 4-...-2, or 7-...-, 15-...- or 18-... ending in 2
    or 3; value widths are 4-...-1, 7-...-1, 15-...-1 or 18-...-1 with the
    same input width as the policy; [log_std] has 2 entries. *)

type version = V1 | V2 | V3 | V4
(** V1 agents see [observe] (4 numbers) and never grab; V2 agents see
    [observe_v2] (7 numbers) and may grab; V3 agents see [observe_v3] (15
    numbers: V2's and the walls and blocks around them) and may grab; V4
    agents see [observe_v4] (18 numbers: V3's and the way to the opponent)
    and may grab. *)

val init : ?version:version -> ?grab:bool -> Random.State.t -> agent
(** [init ~version ~grab rng] is a fresh agent of [version] (default [V1]),
    with a grab output if [grab] (default [false]), weights drawn from [rng]
    and standard deviation [1.]: 4-5-5-2 / 4-16-16-16-1 for [V1],
    7-16-16-2 (or -3) / 7-16-16-16-1 for [V2], 15-32-32-2 (or -3) /
    15-32-32-32-1 for [V3], 18-32-32-2 (or -3) / 18-32-32-32-1 for [V4].
    [init rng] draws exactly
    what it did before V2 existed. A grabbing agent starts with
    [encourage_holding] applied.
    Raises [Invalid_argument] if [grab] is true for a [V1] agent. *)

val hold_bonus : float
(** [6.], what [encourage_holding] adds to the grab logit by default. *)

val encourage_holding : ?strength:float -> agent -> agent
(** [encourage_holding ~strength ag] is [ag] with the last unit of each
    hidden layer of its policy rewired into a path that adds [strength]
    (default [hold_bonus]) to the grab logit while the holding flag of the
    observation is [1.] and nothing while it is [0.]: an agent that holds a
    block then tends to keep holding it, so carrying for a while can happen
    by chance and be learned. Those two units no longer affect the move;
    everything else is unchanged.
    Raises [Invalid_argument] if [ag] is not a V2 or later agent that
    grabs. *)

val version : agent -> version
(** [version ag] is [V1] if [ag]'s networks take 4 inputs, [V2] if 7, [V3]
    if 15 and [V4] if 18. *)

val rank : version -> int
(** [rank v] is [1], [2], [3] or [4] for [V1] to [V4]: newer versions rank
    higher. *)

val grabs : agent -> bool
(** [grabs ag] is whether [ag]'s policy has a grab output. *)

val noise : agent -> float array
(** [noise ag] is the standard deviation of [ag]'s exploration noise on the
    x and y of its move: [exp log_std]. A fresh agent has [[| 1.; 1. |]];
    it usually shrinks as the agent trains. *)

val reset_noise : agent -> agent
(** [reset_noise ag] is [ag] with its exploration noise back to a fresh
    agent's ([noise] [[| 1.; 1. |]]); its mean moves and values are
    unchanged. *)

val upgrade : ?grab:bool -> ?target:version -> Random.State.t -> agent -> agent
(** [upgrade ~grab ~target rng ag] is [ag] as an agent of version [target]
    (default [V2]) whose mean move and value are exactly [ag]'s at every
    position, whatever it sees that [ag] could not (blocks, walls), and whose
    exploration noise is reset to standard deviation [1.] like a fresh
    agent's, so it tries new moves (see [Mlp.widen]; new weights into new
    hidden units are drawn from [rng]). An agent that grabs keeps its grab
    output as it is. One that does not gets one if [grab] (default
    [false]): its weights are [0.] and its bias is [-2.], so it grabs with
    probability about 0.12 at first, and [encourage_holding] is applied, so
    it keeps holding with probability about 0.98 a step once it holds a
    block. Raises [Invalid_argument] if [target] is [V1] or not newer than
    [version ag]. *)

val observe : World.t -> Entity.t -> float array
(** [observe w e] is [[| x; y; ox; oy |]]: the center of [e] and the center
    of the closest living entity of the other role, each measured from the
    middle of the arena ([(arena /. 2., arena /. 2.)]) and divided by
    [arena]. If there is no such entity, [(ox, oy)] is [e]'s own center. *)

val observe_v2 : World.t -> Entity.t -> float array
(** [observe_v2 w e] is [observe w e] followed by [bx; by; holding]:
    [(bx, by)] is the center of the block [e] carries if it carries one, else
    of the closest block (the first in [World.blocks] order on a tie), or
    [e]'s own center if there are no blocks, measured and scaled like
    [observe]; [holding] is [1.] if [e] carries a block, else [0.]. *)

val rays : World.t -> Entity.t -> float array
(** [rays w e] is [e]'s 8 wall sensors: for each direction E, NE, N, NW, W,
    SW, S, SE in turn (N is up, toward smaller y), how far a ray from [e]'s
    center goes before it enters a wall or a block (other than one [e]
    carries), divided by [arena]; at most [1.]. A ray that only grazes an
    edge or corner goes on past it. *)

val ray_features : float array -> float array
(** [ray_features r] is how [observe_v3] shows the 8 rays [r] (in [rays]
    order): [(E-W)/2; (S-N)/2; (E+W)/2; (S+N)/2; (NE+NW+SE+SW)/4;
    (SE+NE-SW-NW)/4; (SE+SW-NE-NW)/4; (SE+NW-NE-SW)/4]. Mirroring the map
    swaps rays, but only multiplies each of these by [sx], [sy], [1], [1],
    [1], [sx], [sy] and [sx *. sy], so [flip_obs] can stay a sign flip; and
    [r] can be recovered from them.
    Requires: [r] has 8 entries. *)

val observe_v3 : World.t -> Entity.t -> float array
(** [observe_v3 w e] is [observe_v2 w e] followed by
    [ray_features (rays w e)]: 15 numbers. *)

val waypoint : World.t -> Entity.t -> Vec2d.t * float
(** [waypoint w e] is [(d, dist)]: [d] is the unit vector from [e]'s center
    toward [Pathfind.next_waypoint] (on [Pathfind.for_entity w e]) to the
    center of the closest living entity of the other role (as in
    [observe]), and [dist] is how far that entity is ([Pathfind.route])
    divided by [arena]. [d] is [Vec2d.zero] if there is no path, with the
    straight distance, and [(Vec2d.zero, 0.)] if there is no such entity. *)

val observe_v4 : World.t -> Entity.t -> float array
(** [observe_v4 w e] is [observe_v3 w e] followed by [dx; dy; dist] where
    [((dx, dy), dist) = waypoint w e]: 18 numbers. *)

val observation : agent -> World.t -> Entity.t -> float array
(** [observation ag w e] is [observe w e] for a V1 agent, [observe_v2 w e]
    for V2, [observe_v3 w e] for V3 and [observe_v4 w e] for V4: what [ag]
    sees. *)

val log_prob : mean:float array -> log_std:float array -> float array -> float
(** [log_prob ~mean ~log_std a] is the log density of [a] under independent
    Gaussians with means [mean] and standard deviations [exp log_std].
    Requires: all three arrays have the same length. *)

val mean : agent -> float array -> float array
(** [mean ag o] is the mean of the direction [ag]'s policy picks at
    observation [o]: [Mlp.forward] of its policy network. *)

val action_log_prob : agent -> float array -> float array -> float
(** [action_log_prob ag o a] is the log probability (density for the move)
    of [ag]'s policy choosing action [a] at observation [o]: the move
    [(a.(0), a.(1))] and, if [ag] grabs, the grab [a.(2)] (0 or 1). *)

val act : Random.State.t -> agent -> float array -> float array * float
(** [act rng ag o] samples an action [a] for observation [o] from [ag]'s
    policy using [rng] (the move, then the grab as [0.] or [1.] if [ag]
    grabs), and is [(a, action_log_prob ag o a)]. *)

val noise_halflife : float
(** [0.5], the suggested exploration noise halflife in game seconds (see
    [noise_rho]). *)

val noise_rho : ?halflife:float -> dt:float -> unit -> float
(** [noise_rho ~halflife ~dt ()] is how much of its last value the
    exploration noise keeps from one decision to the next when decisions
    are [dt] game seconds apart: [0.5 ** (dt /. halflife)], so after
    [halflife] (default [noise_halflife]) seconds it has forgotten half.
    [0.] if [halflife <= 0.]: fresh noise every decision. *)

val next_noise : Random.State.t -> rho:float -> float array option -> float array
(** [next_noise rng ~rho prev] is the next exploration noise of a move, 2
    numbers: fresh standard normals drawn from [rng] if [prev] is [None] or
    [rho <= 0.], otherwise [rho *. p + sqrt (1 - rho^2) *. z] for each entry
    [p] of [prev] and fresh standard normal [z] (an AR(1) process). If
    [prev] is standard normal, so is each entry of the result, so a move
    taken with it on its own still has the density [log_prob] gives.
    Always draws exactly 2 normals from [rng].
    Requires: [0. <= rho < 1.]; [prev], if any, has 2 entries. *)

val act_with : Random.State.t -> agent -> noise:float array -> float array -> float array * float
(** [act_with rng ag ~noise o] is [act rng ag o] with the move's standard
    normal noise given: the move is the policy's mean plus [noise] times
    [noise ag], entry by entry; the grab, if [ag] grabs, is still drawn from
    [rng]. Is [(a, action_log_prob ag o a)].
    Requires: [noise] has 2 entries. *)

val to_action : float array -> Strategy.action
(** [to_action a] is the move [(a.(0), a.(1))] that grabs if [a] has a third
    entry above [0.5]. *)

val best_action : agent -> float array -> Strategy.action
(** [best_action ag o] is the most likely action at [o], without the
    exploration noise: the mean move, grabbing if the grab logit is above
    [0.]. *)

val value : agent -> float array -> float
(** [value ag o] is [ag]'s value network on observation [o]. *)

val gae :
  ?bootstrap:float ->
  gamma:float ->
  lambda:float ->
  rewards:float array ->
  values:float array ->
  unit ->
  float array * float array
(** [gae ~bootstrap ~gamma ~lambda ~rewards ~values ()] is
    [(advantages, returns)] for one episode whose value after its last step
    is [bootstrap]: [0.] (the default) if the episode really ended there, or
    the value network's guess for the state it stopped in if it was cut off
    by a time limit:
    [delta_t = r_t + gamma * v_(t+1) - v_t],
    [adv_t = delta_t + gamma * lambda * adv_(t+1)] and
    [ret_t = adv_t + v_t].
    Raises [Invalid_argument] if the arrays differ in length. *)

type sample = {
  obs : float array;
  act : float array;
  logp : float;  (** log probability of [act] when it was taken *)
  adv : float;
  ret : float;
}
(** One step of experience, ready for [update]. *)

type learner
(** An agent together with its Adam optimizer state. *)

val learner : agent -> learner
(** [learner ag] starts training [ag] with fresh optimizer state. *)

val agent : learner -> agent
(** [agent l] is the agent [l] is training. *)

val update : Torch_backend.t -> Random.State.t -> learner -> sample array -> learner
(** [update backend rng l samples] runs the PPO update on [samples] in
    [backend] (PyTorch): advantages are normalized, then for each epoch the
    samples are shuffled with [rng] and split into minibatches, and each
    minibatch takes one Adam step on the clipped policy loss (policy and
    [log_std]) and one on the squared error of the value network, each plus
    [symmetry_coef] times its part of [symmetry_loss]. [l] unchanged if
    [samples] is empty (then [backend] is not used).
    Raises [Failure] if [backend] fails. *)

val torch_losses :
  Torch_backend.t -> learner -> sample array -> (float * float) * (float * float)
(** [torch_losses backend l samples] is [(losses l samples, symmetry_loss l
    samples)] as computed by [backend] instead of in OCaml, without
    changing [l]. They agree up to rounding; a test checks that the PyTorch
    losses match the ones here. *)

val losses : learner -> sample array -> float * float
(** [losses l samples] is [(policy, value)]: the clipped policy loss and the
    value network's mean squared error that [update] minimizes (without the
    symmetry penalty), for [l]'s
    current networks on all of [samples] (advantages normalized as in
    [update]). A value loss that stays high while the policy loss settles
    hints that the value network is too small for the returns.
    [(nan, nan)] if [samples] is empty. *)

val symmetry_loss : learner -> sample array -> float * float
(** [symmetry_loss l samples] is [(policy, value)]: how far [l]'s networks
    are from mirror-symmetric at the observations of [samples]. For the
    policy it is the mean, over [flips] [g], samples [o] and every
    policy output, of the square of [mean (flip_obs g o) - flip_act g (mean o)];
    for the value, of [value (flip_obs g o) - value o]. [0.] for networks
    that are exactly symmetric. [(nan, nan)] if [samples] is empty. *)

val write : out_channel -> agent -> unit
(** [write oc ag] writes [ag]'s networks and [log_std] to [oc] as text. *)

val read : Scanf.Scanning.in_channel -> agent
(** [read ic] reads back an agent written by [write], of any version.
    Raises [Failure] or [Scanf.Scan_failure] if [ic] does not hold one, or
    if its widths break the representation invariant. *)
