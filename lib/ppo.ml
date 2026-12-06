
(* ---------- hyperparameters ---------- *)

(* Width of [World.default] in pixels. Positions are measured from the
   middle of the arena and divided by this, so the networks get inputs in
   -0.5..0.5 and mirroring the map in x or y is just negating that
   coordinate (see [flips]). *)
let arena = 400.

(* Discount halflife in game seconds: a reward this far ahead counts half
   as much as one now, 2 halflives a quarter, and so on, whatever the step
   size. A hider's return is 1 - 0.5^(seconds survived / halflife) (see
   [Trainer.survival_reward]), so this is also the survival time that
   scores 0.5. Lower it to make the agents care more about the near
   future; keep the round length (--time) well above it. *)
let halflife = 20.

(* The per-step discount for steps [dt] seconds apart: 0.5^(dt / halflife).
   At [Trainer.dt] = 0.05 that is about 0.9983. *)
let gamma ~dt = 0.5 ** (dt /. halflife)

(* GAE lambda: how far advantages look ahead before trusting the value
   network. 0 = one-step TD (low variance, biased by a bad critic); 1 = full
   Monte Carlo return (unbiased, noisy); 0.95 is the usual middle.
   Set as a halflife in game seconds, like [halflife]: after this long, the
   advantage leans half on the rewards seen and half on the value network.
   5 s gives lambda of about 0.993 at [Trainer.dt] = 0.05. At 0.7 s
   (lambda 0.95) the hider only saw about a second ahead, learned to run
   straight away from the hunter and got cornered (survival fell from ~10 s
   to ~6 s); at 5 s it learned to survive ~25 s on average over 200 rounds
   against the greedy hunter. Raising it to [halflife] would almost turn
   off what GAE does. *)
let lambda_halflife = 5.

(* The per-step GAE lambda for steps [dt] seconds apart. *)
let lambda ~dt = 0.5 ** (dt /. lambda_halflife)

(* PPO clip range. In one update the new/old action probability ratio only
   counts inside [1 - clip, 1 + clip], so the policy cannot move too far
   from the one that collected the data. Smaller = more cautious updates. *)
let clip = 0.2

(* Adam learning rate for both the policy and value networks. Too high and
   training swings or diverges; too low and it barely moves. At 3e-4 the
   policy hardly changed in 200 rounds (its mean stayed about 0.1 against
   noise of std 1, so the hider wandered at random). *)
let lr = 3e-3

(* Passes over the same batch of samples per update. More reuses data
   harder but drifts further from the data-collecting policy (clip only
   partly guards against that). *)
let epochs = 4

(* Samples per gradient step. One round of 20 s is about 400 samples per
   side, so --batch=10 rounds gives roughly 16 steps per epoch. Smaller =
   more, noisier steps. *)
let minibatch = 256

(* Weight of the symmetry penalty (issue #36) against the PPO losses. The
   map looks the same mirrored left-right or top-bottom, so the best move in
   a mirrored position is the mirrored move and the value is the same;
   [update] adds this times the mean squared difference from that to both
   losses, so what is learned on one side of the map carries over to the
   other three. 0 turns it off. *)
let symmetry_coef = 1.

let log_2pi = log (2. *. Float.pi)

type agent = { policy : Mlp.t; value : Mlp.t; log_std : float array }

type version = V1 | V2 | V3 | V4

(* how many numbers [observe] / [observe_v2] / [observe_v3] / [observe_v4]
   give *)
let obs_width = function V1 -> 4 | V2 -> 7 | V3 -> 15 | V4 -> 18

(* Layer widths. V1: 4 inputs (see [observe]), two hidden layers of 5, then
   2 outputs (the mean move x, y) for the policy or 1 (the expected return)
   for the value network. V2: 7 inputs (see [observe_v2]), hidden layers of
   16, and a third policy output, the grab logit, if the side can grab.
   V3: 15 inputs (see [observe_v3]: V2's and 8 wall sensors), hidden layers
   of 32, since it has twice as much to make sense of. V4: 18 inputs (V3's
   and the way to the opponent, see [observe_v4]), same hidden layers.
   Wider/deeper can learn more but trains slower. [log_std] is the log of
   the exploration noise on the move; 0 means standard deviation 1, and it
   is learned along with the policy. *)
let policy_sizes ~grab = function
  | V1 -> [ 4; 5; 5; 2 ]
  | V2 -> [ 7; 16; 16; (if grab then 3 else 2) ]
  | (V3 | V4) as v -> [ obs_width v; 32; 32; (if grab then 3 else 2) ]

let value_sizes = function
  | (V1 | V2) as v -> [ obs_width v; 16; 16; 16; 1 ]
  | (V3 | V4) as v -> [ obs_width v; 32; 32; 32; 1 ]

let init_plain ~version ~grab rng =
  if version = V1 && grab then invalid_arg "Ppo.init: a V1 agent cannot grab";
  {
    policy = Mlp.init rng (policy_sizes ~grab version);
    value = Mlp.init rng (value_sizes version);
    log_std = [| 0.; 0. |];
  }

let hold_bonus = 6.

(* Wires the last unit of each hidden layer into a path that is on only
   while the holding flag (input 6, in V2 and later) is 1: holding -> unit 1
   -> unit 2 -> grab logit, adding [strength] to the logit while holding and
   nothing otherwise. Those units no longer affect the move. *)
let encourage_holding ?(strength = hold_bonus) ag =
  match (Mlp.sizes ag.policy, Mlp.params ag.policy) with
  | [ n; h1; h2; 3 ], [ w1; b1; w2; b2; w3; b3 ] when n >= 7 ->
      let k1 = h1 - 1 and k2 = h2 - 1 and gain = 3. in
      for i = 0 to n - 1 do
        w1.((i * h1) + k1) <- (if i = 6 then gain else 0.)
      done;
      b1.(k1) <- 0.;
      for i = 0 to h1 - 1 do
        w2.((i * h2) + k2) <- (if i = k1 then gain else 0.)
      done;
      for j = 0 to h2 - 1 do
        if j <> k2 then w2.((k1 * h2) + j) <- 0.
      done;
      b2.(k2) <- 0.;
      (* the path's output when holding is tanh (gain * tanh gain) *)
      w3.(k2 * 3) <- 0.;
      w3.((k2 * 3) + 1) <- 0.;
      w3.((k2 * 3) + 2) <- strength /. tanh (gain *. tanh gain);
      { ag with policy = Mlp.with_params ag.policy [ w1; b1; w2; b2; w3; b3 ] }
  | _ -> invalid_arg "Ppo.encourage_holding: not a V2 or later agent that grabs"

let init ?(version = V1) ?(grab = false) rng =
  let ag = init_plain ~version ~grab rng in
  if grab then encourage_holding ag else ag

let noise ag = Array.map exp ag.log_std
let reset_noise ag = { ag with log_std = [| 0.; 0. |] }

(* [read] and [init] only make networks with 4, 7, 15 or 18 inputs *)
let version ag =
  match List.hd (Mlp.sizes ag.policy) with 4 -> V1 | 7 -> V2 | 15 -> V3 | _ -> V4
let last l = List.nth l (List.length l - 1)
let grabs ag = last (Mlp.sizes ag.policy) = 3

(* the grab logit's bias for a freshly upgraded hider: sigmoid (-2) is
   about 0.12, so it starts out grabbing now and then *)
let upgrade_grab_bias = -2.

let rank = function V1 -> 1 | V2 -> 2 | V3 -> 3 | V4 -> 4

let upgrade ?(grab = false) ?(target = V2) rng ag =
  if rank (version ag) >= rank target then
    invalid_arg "Ppo.upgrade: agent is already at that version or newer";
  (* a side that grabs keeps grabbing; [grab] can only add the output *)
  let had = grabs ag in
  let grab = grab || had in
  let policy = Mlp.widen rng ag.policy (policy_sizes ~grab target) in
  let policy =
    if had || not grab then policy
    else
      let ps = List.rev (Mlp.params policy) in
      let b = List.hd ps in
      b.(2) <- upgrade_grab_bias;
      Mlp.with_params policy (List.rev ps)
  in
  (* exploration starts over at a fresh agent's level: a trained agent's
     small noise would keep it repeating moves that suited the old map *)
  let up = { policy; value = Mlp.widen rng ag.value (value_sizes target); log_std = [| 0.; 0. |] } in
  if grab && not had then encourage_holding up else up

(* ---------- symmetry ---------- *)

(* The three mirrorings of the map other than doing nothing, as the sign
   they multiply x and y by: left-right, top-bottom, and both. Observations
   are measured from the middle of the arena, so that is all they do. *)
let flips = [ (-1., 1.); (1., -1.); (-1., -1.) ]

(* what each of the wall sensor features of [observe_v3] is multiplied by;
   see [ray_features] for why these are all signs *)
let ray_signs (sx, sy) = [| sx; sy; 1.; 1.; 1.; sx; sy; sx *. sy |]

(* what each observation entry is multiplied by: the first 6 entries are
   x, y pairs, the holding flag (entry 6) does not change, the wall sensors
   (entries 7 to 14) follow [ray_signs], the waypoint direction (15, 16) is
   an x, y pair and the path distance (17) does not change *)
let obs_signs ((sx, sy) as g) n =
  let rays = ray_signs g in
  Array.init n (fun i ->
      if i < 6 then if i mod 2 = 0 then sx else sy
      else if i >= 7 && i - 7 < Array.length rays then rays.(i - 7)
      else if i = 15 then sx
      else if i = 16 then sy
      else 1.)
let flip_obs g o = Array.map2 ( *. ) (obs_signs g (Array.length o)) o

(* the move mirrors, the grab (if any) does not *)
let flip_act (sx, sy) a =
  Array.mapi (fun i x -> if i = 0 then sx *. x else if i = 1 then sy *. x else x) a

(* ---------- acting ---------- *)

let center e = Rect.center (Entity.hitbox e)

(* the center of the closest living entity of the other role from [e], if
   any; strict < keeps the earlier entity on a tie *)
let closest_opponent w (e : Entity.t) =
  let me = center e in
  List.fold_left
    (fun best (o : Entity.t) ->
      if not (o.alive && o.role <> e.role) then best
      else
        let c = center o in
        match best with
        | Some b when Vec2d.dist me b <= Vec2d.dist me c -> best
        | _ -> Some c)
    None (World.entities w)

let observe w (e : Entity.t) =
  let me = center e in
  let other = Option.value (closest_opponent w e) ~default:me in
  let mid = arena /. 2. in
  Array.map (fun v -> (v -. mid) /. arena) [| me.x; me.y; other.x; other.y |]

let observe_v2 w (e : Entity.t) =
  let base = observe w e in
  let me = center e in
  let block, holding =
    match World.held_block w e.id with
    | Some i -> (Some (Rect.center (List.nth (World.blocks w) i)), 1.)
    | None ->
        (* strict < keeps the earlier block on a tie *)
        ( List.fold_left
            (fun best b ->
              let c = Rect.center b in
              match best with
              | Some p when Vec2d.dist me p <= Vec2d.dist me c -> best
              | _ -> Some c)
            None (World.blocks w),
          0. )
  in
  let b = Option.value block ~default:me in
  let mid = arena /. 2. in
  Array.append base [| (b.x -. mid) /. arena; (b.y -. mid) /. arena; holding |]

(* ---------- wall sensors ---------- *)

(* The 8 ray directions, E, NE, N, NW, W, SW, S, SE (unit length; y grows
   downward, so N is -y). *)
let ray_dirs =
  let d = 1. /. sqrt 2. in
  Vec2d.
    [|
      { x = 1.; y = 0. }; { x = d; y = -.d }; { x = 0.; y = -1. }; { x = -.d; y = -.d };
      { x = -1.; y = 0. }; { x = -.d; y = d }; { x = 0.; y = 1. }; { x = d; y = d };
    |]

(* How far a ray from [p] in unit direction [d] goes before it enters the
   inside of [r] (slab method): [0.] if [p] is inside [r], [infinity] if it
   misses or only grazes an edge or corner. *)
let ray_hit (p : Vec2d.t) (d : Vec2d.t) (r : Rect.t) =
  let axis lo hi p d =
    if d = 0. then if lo < p && p < hi then Some (neg_infinity, infinity) else None
    else
      let t1 = (lo -. p) /. d and t2 = (hi -. p) /. d in
      Some (Float.min t1 t2, Float.max t1 t2)
  in
  match (axis r.pos.x (r.pos.x +. r.w) p.x d.x, axis r.pos.y (r.pos.y +. r.h) p.y d.y) with
  | Some (ex, lx), Some (ey, ly) ->
      let enter = Float.max ex ey and leave = Float.min lx ly in
      if enter < leave && leave > 0. then Float.max 0. enter else infinity
  | _ -> infinity

let rays w (e : Entity.t) =
  let held = World.held_block w e.id in
  let obstacles = World.walls w @ List.filteri (fun i _ -> Some i <> held) (World.blocks w) in
  let me = center e in
  Array.map
    (fun d ->
      let hit = List.fold_left (fun m r -> Float.min m (ray_hit me d r)) arena obstacles in
      hit /. arena)
    ray_dirs

(* Mirroring the map swaps rays (left-right swaps E and W, NE and NW, ...),
   but the symmetry penalty (and python/ppo_torch.py) can only multiply each
   input by a sign. So the network does not see the 8 rays themselves but 8
   sums and differences of them, each of which mirroring only multiplies by
   1, sx, sy or sx * sy ([ray_signs]). Together they still say exactly what
   the rays do: the change is invertible. *)
let ray_features r =
  let e = r.(0) and ne = r.(1) and n = r.(2) and nw = r.(3) in
  let w = r.(4) and sw = r.(5) and s = r.(6) and se = r.(7) in
  [|
    (e -. w) /. 2.;
    (s -. n) /. 2.;
    (e +. w) /. 2.;
    (s +. n) /. 2.;
    (ne +. nw +. se +. sw) /. 4.;
    (se +. ne -. sw -. nw) /. 4.;
    (se +. sw -. ne -. nw) /. 4.;
    (se +. nw -. ne -. sw) /. 4.;
  |]

let observe_v3 w e = Array.append (observe_v2 w e) (ray_features (rays w e))

(* ---------- the way to the opponent ---------- *)

let waypoint w (e : Entity.t) =
  let me = center e in
  match closest_opponent w e with
  | None -> (Vec2d.zero, 0.)
  | Some other -> (
      match Pathfind.route (Pathfind.for_entity w e) ~from:me ~to_:other with
      | None -> (Vec2d.zero, Vec2d.dist me other /. arena)
      | Some (p, d) -> (Vec2d.normalize (Vec2d.sub p me), d /. arena))

let observe_v4 w e =
  let (d : Vec2d.t), dist = waypoint w e in
  Array.append (observe_v3 w e) [| d.x; d.y; dist |]

let observation ag w e =
  match version ag with
  | V1 -> observe w e
  | V2 -> observe_v2 w e
  | V3 -> observe_v3 w e
  | V4 -> observe_v4 w e

let log_prob ~mean ~log_std a =
  let total = ref 0. in
  Array.iteri
    (fun i x ->
      let z = (x -. mean.(i)) /. exp log_std.(i) in
      total := !total -. (0.5 *. z *. z) -. log_std.(i) -. (0.5 *. log_2pi))
    a;
  !total

(* a standard normal sample (Box-Muller); 1 - u keeps log away from 0 *)
let normal rng =
  let u = 1. -. Random.State.float rng 1. and v = Random.State.float rng 1. in
  sqrt (-2. *. log u) *. cos (2. *. Float.pi *. v)

let mean ag o = Mlp.forward ag.policy o

(* log (sigmoid x), without overflow for large |x| *)
let log_sigmoid x = if x >= 0. then -.log1p (exp (-.x)) else x -. log1p (exp x)

let sigmoid x = 1. /. (1. +. exp (-.x))

(* the move part (first 2 entries) is Gaussian; a third entry, the grab, is
   1 with probability sigmoid of the third output *)
let policy_log_prob ~out ~log_std a =
  let move = log_prob ~mean:(Array.sub out 0 2) ~log_std (Array.sub a 0 2) in
  if Array.length out = 3 then
    let l = out.(2) in
    move +. (a.(2) *. log_sigmoid l) +. ((1. -. a.(2)) *. log_sigmoid (-.l))
  else move

let action_log_prob ag o a = policy_log_prob ~out:(mean ag o) ~log_std:ag.log_std a

(* Exploration noise halflife in game seconds: how long it takes the noise
   on a move to forget half of where it was (see [noise_rho]). 0 draws it
   fresh every decision, so the move shakes; a few tenths of a second makes
   it sweep. *)
let noise_halflife = 0.5

let noise_rho ?(halflife = noise_halflife) ~dt () =
  if halflife <= 0. then 0. else 0.5 ** (dt /. halflife)

(* AR(1): every entry stays standard normal on its own, whatever [rho], so
   the per-step Gaussian [log_prob] is still the right density of each move
   taken alone *)
let next_noise rng ~rho prev =
  let fresh = Array.init 2 (fun _ -> normal rng) in
  match prev with
  | Some p when rho > 0. ->
      let k = sqrt (1. -. (rho *. rho)) in
      Array.mapi (fun i z -> (rho *. p.(i)) +. (k *. z)) fresh
  | _ -> fresh

let act_with rng ag ~noise o =
  let out = Mlp.forward ag.policy o in
  let move = Array.init 2 (fun i -> out.(i) +. (exp ag.log_std.(i) *. noise.(i))) in
  let a =
    if Array.length out = 3 then
      Array.append move [| (if Random.State.float rng 1. < sigmoid out.(2) then 1. else 0.) |]
    else move
  in
  (a, policy_log_prob ~out ~log_std:ag.log_std a)

(* draws the move's noise, then the grab, in the order [act] always has *)
let act rng ag o = act_with rng ag ~noise:(next_noise rng ~rho:0. None) o

let to_action a =
  Strategy.{ dir = Vec2d.{ x = a.(0); y = a.(1) }; grab = Array.length a = 3 && a.(2) > 0.5 }

let best_action ag o =
  let out = mean ag o in
  Strategy.{ dir = Vec2d.{ x = out.(0); y = out.(1) }; grab = Array.length out = 3 && out.(2) > 0. }

let value ag o = (Mlp.forward ag.value o).(0)

(* ---------- advantages ---------- *)

let gae ?(bootstrap = 0.) ~gamma ~lambda ~rewards ~values () =
  let n = Array.length rewards in
  if Array.length values <> n then invalid_arg "Ppo.gae: length mismatch";
  let adv = Array.make n 0. in
  let next_adv = ref 0. and next_v = ref bootstrap in
  for t = n - 1 downto 0 do
    let delta = rewards.(t) +. (gamma *. !next_v) -. values.(t) in
    adv.(t) <- delta +. (gamma *. lambda *. !next_adv);
    next_adv := adv.(t);
    next_v := values.(t)
  done;
  (adv, Array.mapi (fun t a -> a +. values.(t)) adv)

(* ---------- training ---------- *)

type sample = {
  obs : float array;
  act : float array;
  logp : float;
  adv : float;
  ret : float;
}

(* Adam's standard settings. beta1: decay of the running mean of gradients
   (momentum). beta2: decay of the running mean of squared gradients (the
   per-parameter step scale). eps: keeps the division away from 0. Rarely
   worth changing. The Adam step itself runs in python/ppo_torch.py. *)
let beta1 = 0.9
let beta2 = 0.999
let eps = 1e-8

(* The learner's Adam state: running means [m] and [v] of each parameter
   array's gradient (same shapes as the parameters) for the policy (whose
   last array is log_std) and the value network, and how many steps both
   have taken. *)
type learner = {
  ag : agent;
  policy_m : float array list;
  policy_v : float array list;
  value_m : float array list;
  value_v : float array list;
  steps : int;
}

let policy_params ag = Mlp.params ag.policy @ [ Array.copy ag.log_std ]
let zeros = List.map (fun p -> Array.make (Array.length p) 0.)

let learner ag =
  let pz = zeros (policy_params ag) and vz = zeros (Mlp.params ag.value) in
  { ag; policy_m = pz; policy_v = pz; value_m = vz; value_v = vz; steps = 0 }

let agent l = l.ag

let normalize_adv samples =
  let n = float (Array.length samples) in
  let mu = Array.fold_left (fun acc s -> acc +. s.adv) 0. samples /. n in
  let var =
    Array.fold_left (fun acc s -> acc +. ((s.adv -. mu) ** 2.)) 0. samples /. n
  in
  let sd = sqrt var +. 1e-8 in
  Array.map (fun s -> { s with adv = (s.adv -. mu) /. sd }) samples

(* a random order of 0 .. n - 1 (Fisher-Yates) *)
let permutation rng n =
  let a = Array.init n Fun.id in
  for i = n - 1 downto 1 do
    let j = Random.State.int rng (i + 1) in
    let t = a.(i) in
    a.(i) <- a.(j);
    a.(j) <- t
  done;
  a

let widths n = String.concat "," (List.map string_of_int (Mlp.sizes n))

(* the [count] arrays at the front of [floats], with [like]'s lengths, and
   the rest *)
let split like floats =
  let pos = ref 0 in
  let arrs =
    List.map
      (fun p ->
        let a = Array.sub floats !pos (Array.length p) in
        pos := !pos + Array.length p;
        a)
      like
  in
  (arrs, Array.sub floats !pos (Array.length floats - !pos))

(* Sends [l] and the normalized [samples] to the backend for [epochs]
   passes in the orders [orders]; is the updated learner and the losses the
   backend computed before updating: (policy, value, policy asymmetry,
   value asymmetry). *)
let torch_update backend l samples orders =
  let pp = policy_params l.ag and vp = Mlp.params l.ag.value in
  (* each mirroring as the signs it multiplies every observation entry by *)
  let n_obs = List.hd (Mlp.sizes l.ag.policy) in
  let flips =
    String.concat ";"
      (List.map
         (fun g ->
           String.concat ","
             (Array.to_list (Array.map (fun s -> string_of_int (truncate s)) (obs_signs g n_obs))))
         flips)
  in
  let line =
    Printf.sprintf
      "update policy=%s value=%s n=%d epochs=%d minibatch=%d steps=%d clip=%s \
       lr=%s beta1=%s beta2=%s eps=%s symmetry=%s flips=%s"
      (widths l.ag.policy) (widths l.ag.value) (Array.length samples)
      (List.length orders) minibatch l.steps (Torch_backend.hex clip)
      (Torch_backend.hex lr) (Torch_backend.hex beta1) (Torch_backend.hex beta2)
      (Torch_backend.hex eps) (Torch_backend.hex symmetry_coef) flips
  in
  let sample s = Array.concat [ s.obs; s.act; [| s.logp; s.adv; s.ret |] ] in
  let floats =
    Array.concat
      (List.concat
         [
           pp; l.policy_m; l.policy_v; vp; l.value_m; l.value_v;
           Array.to_list (Array.map sample samples);
           List.map (Array.map float) orders;
         ])
  in
  let words, reply = Torch_backend.request backend line floats in
  let pp', rest = split pp reply in
  let pm, rest = split pp rest in
  let pv, rest = split pp rest in
  let vp', rest = split vp rest in
  let vm, rest = split vp rest in
  let vv, _ = split vp rest in
  let steps, before =
    match words with
    | steps :: losses when List.length losses = 4 ->
        (int_of_string steps, Array.of_list (List.map float_of_string losses))
    | _ -> failwith "Ppo.update: bad reply from the backend"
  in
  let k = List.length pp' - 1 in
  let ag =
    {
      policy = Mlp.with_params l.ag.policy (List.filteri (fun i _ -> i < k) pp');
      value = Mlp.with_params l.ag.value vp';
      log_std = List.nth pp' k;
    }
  in
  ( { ag; policy_m = pm; policy_v = pv; value_m = vm; value_v = vv; steps },
    before )

let update backend rng l samples =
  if Array.length samples = 0 then l
  else
    let samples = normalize_adv samples in
    let n = Array.length samples in
    let orders = List.init epochs (fun _ -> permutation rng n) in
    fst (torch_update backend l samples orders)

let torch_losses backend l samples =
  if Array.length samples = 0 then ((nan, nan), (nan, nan))
  else
    let _, b = torch_update backend l (normalize_adv samples) [] in
    ((b.(0), b.(1)), (b.(2), b.(3)))

let mean_of f xs = Array.fold_left (fun acc x -> acc +. f x) 0. xs /. float (Array.length xs)

let losses l samples =
  if Array.length samples = 0 then (nan, nan)
  else
    let s = normalize_adv samples and ag = l.ag in
    let surrogate s =
      let ratio = exp (action_log_prob ag s.obs s.act -. s.logp) in
      let clipped = Float.max (Float.min ratio (1. +. clip)) (1. -. clip) in
      Float.min (ratio *. s.adv) (clipped *. s.adv)
    in
    ( -.mean_of surrogate s,
      mean_of (fun s -> (value ag s.obs -. s.ret) ** 2.) s )

(* the mean over [flips] of [f g s] for every sample [s] *)
let over_flips f samples =
  List.fold_left (fun acc g -> acc +. mean_of (f g) samples) 0. flips
  /. float (List.length flips)

let symmetry_loss l samples =
  if Array.length samples = 0 then (nan, nan)
  else
    let ag = l.ag in
    (* the mean over every policy output, the grab logit included *)
    let policy g s =
      let a = mean ag (flip_obs g s.obs) and b = flip_act g (mean ag s.obs) in
      let sq = Array.map2 (fun x y -> (x -. y) ** 2.) a b in
      Array.fold_left ( +. ) 0. sq /. float (Array.length sq)
    in
    let value g s = (value ag (flip_obs g s.obs) -. value ag s.obs) ** 2. in
    (over_flips policy samples, over_flips value samples)

(* ---------- saving ---------- *)

let write oc ag =
  Mlp.write oc ag.policy;
  Mlp.write oc ag.value;
  Printf.fprintf oc "log_std %h %h\n" ag.log_std.(0) ag.log_std.(1)

let read ic =
  let policy = Mlp.read ic in
  let value = Mlp.read ic in
  let log_std = Scanf.bscanf ic " log_std %h %h" (fun a b -> [| a; b |]) in
  let ps = Mlp.sizes policy and vs = Mlp.sizes value in
  let ok =
    match (List.hd ps, last ps) with
    | 4, 2 | 7, 2 | 7, 3 | 15, 2 | 15, 3 | 18, 2 | 18, 3 -> List.hd vs = List.hd ps && last vs = 1
    | _ -> false
  in
  if not ok then failwith "Ppo.read: networks have the wrong input or output widths";
  { policy; value; log_std }
