# Handoff: getting the AI to actually play well

State as of Dec 6, branch `2026-12-06-pathfind` (commits `f24c9bd`, `455d07e`,
`9aaedf8`, plus uncommitted work below). All 336 tests pass (`dune test`).

## Update (later Dec 6): smoother movement and no more hovering

Done since the rest of this file was written:

- **1a action repeat:** `train.exe --repeat=N` / `Trainer.play_ppo ~repeat`.
  One sample per decision; the rewards of the steps a decision lasts are
  summed with per-step discounting, path shaping is paid once per decision
  (telescoped), and GAE uses `gamma`/`lambda` at `N * dt`. The repeat is
  saved in the model file (`Weights.t.repeat`, a `repeat N` line, absent =
  1) and `main.exe`, `showcase.exe` and `eval.exe` play it at that rate
  (`Trainer.repeat ~every`). Training is about 2x faster (not 4x: updates
  and drawing).
- **1b correlated noise:** `--noise-halflife=S` (`Ppo.next_noise`, AR(1)).
  Each move's log probability is still its own per-step Gaussian, as the
  handoff suggested.
- **2 hovering:** `Trainer.noisy_player ~scale ~rho`; `main.exe` plays
  model opponents at `--noise=0.5` (default) with drifting noise.
- **New model `models/blocks-smooth.txt`** (4000 rounds from
  `blocks-waypoint`, `--repeat=4 --noise-halflife=0.5 --batch=20
  --path-shaping=0.5 --seed=31`), with a showcase stage. Best moves:
  hunter slow near the hider on 0.1% of steps (was 75.5%), hider reverses
  4.6% of moves (was 12.5%), both sides move at 82-92% of full speed. The
  hunter's reversal rate at best moves is unchanged (6.2%); with
  `--noise=0.5` it is 3.7%.
- **3 tooling (not trained yet):** `--freeze-hunter`, `--detour-bonus=X`
  (pays the hider for `Trainer.forced_detour`, capped at 100 units), and
  `eval.exe` reports forced detours. Next: run
  `train.exe --in=models/blocks-smooth.txt --freeze-hunter --detour-bonus=1`
  and watch the detour and carry numbers in `eval.exe`; then 3.3 and 3.4.
- `eval.exe` now also has `--noise`, `--noise-halflife` and `--repeat`, and
  reports speed and reversals for both sides and the hovering stat.

Still open: problem 4 (the hunter is too strong: the hider survives 0-3%
of rounds), problem 3 (training), and everything from "Next moves" 3.3 on.
Every result is still a single training run.

## Where things stand

The hunter can now find its way around walls. Getting there took three steps,
each trained 2000 rounds on top of the last (see `models/` and
`models/history/`):

| model | network sees | hunter stuck (share of steps) | follows path when blocked | hider wins (with noise) |
|---|---|---|---|---|
| `blocks-throttle.txt` | positions + closest block (V2) | 61% | 3% | 64% |
| `history/blocks-rays.txt` | + 8 wall/block rays (V3) | 28% (76% in corners) | 3% | 17% |
| `history/blocks-path-shaping.txt` | V3, trained with the path reward | 84% (91% in corners) | 10% | 26% |
| `blocks-waypoint.txt` | + direction and distance along the shortest path (V4) | 0% | 72% | 0% |

The waypoint hunter navigates, but the game is now lopsided and still doesn't
look right. These are the problems, roughly in order of how much they hurt.

## Known problems

1. **Jittery movement, both sides.** Every agent picks a fresh direction 20
   times a second with no memory of its last move, and training (and the
   showcase's new stages) add independent random noise on every step. Even
   playing its best moves, the waypoint hunter reverses direction on 7.8% of
   its moves (`eval.exe`).
2. **The hunter hovers next to the hider.** `main.exe` plays each model's
   single best move (`Trainer.best_player`). Within 80 units of the hider the
   V4 hunter asks to move slowly 73% of the time, though with exploration noise
   it catches almost every time. Most likely lunging left and lunging right
   both work, and the network's single best move averages them to about
   standing still.
   *Reproduce:* `dune exec bin/main.exe`, pick hider vs `blocks-waypoint`,
   stand near the hunter in the open.
3. **The hider doesn't use boxes.** It carried a box on 0% of steps in
   `eval.exe`, even after rewiring it to keep holding (`--encourage-holding`)
   and paying it for shielding (`--shield-bonus`). The one time we saw it win,
   it trapped the hunter behind a box, which is the behavior to reward.
4. **The hunter always knows where the hider is,** so it is too strong
   (hider survives 0/100 rounds with noise). The planned fix, knowing only
   what it can see, was never built.
5. **Training is slow with pathfinding:** the path reward and the V4 inputs
   find a path every step, about 3.5x slower than without.
6. **Every result is a single training run** with one seed; the numbers
   above could move between runs.

## Next moves

### 1. Smoother movement (problem 1); start here

From least to most work. Doing (a) and (b) first is recommended.

- **(a) Decide less often (action repeat).** Let an agent decide every 4
  steps (0.2 s) and repeat the move in between. That means the recorder in
  `Trainer.play_ppo` (`lib/trainer.ml`), `Trainer.best_player`, and the
  showcase's sampling player. Training runs about 4x faster and old models
  still work. Watch whether the hunter becomes too slow to react up close.
- **(b) Smoother exploration noise.** In `Ppo.act`, make each step's noise
  mostly carry over from the last step (an Ornstein-Uhlenbeck / AR(1)
  process) instead of drawing it fresh. Exploration then sweeps instead of
  shaking. Careful: the log probability PPO uses must still match how actions
  are sampled, so keep the per-step Gaussian around the mean and only
  correlate how the noise is drawn, or treat the noise state as part of the
  observation.
- **(c) Momentum.** Make an entity's velocity turn gradually toward the
  direction it asks for, and give the network its own velocity as 2 more
  inputs (a V5, upgradable with `Ppo.upgrade` like V3 and V4). Smooth by
  construction. This touches `Physics.displacement`, `Game.step` and
  `Entity` (which needs a velocity field).
- **(d) Heading + turn-rate actions.** The network outputs a turn rate and a
  speed, and the game keeps each entity's heading. Most natural, but the
  outputs change meaning, so models can't be upgraded and both sides train
  from scratch. This touches `Strategy.action`, `Entity`, `Physics`, the
  mirror signs (`Ppo.flip_act`; a turn rate flips sign under a single
  mirror) and `python/ppo_torch.py`.
- **(e) The jitter penalty** already exists (`--jitter=0.05`), but it only
  discourages jitter; it doesn't remove what causes it.

### 2. Stop the hovering (problem 2)

- Play AI opponents with a fraction of their trained noise instead of the
  pure best move: add a `Trainer.noisy_player ~scale ag` and use it in
  `bin/main.ml` (`opponent`). This also makes the AI less perfect, which
  helps with problem 4. The showcase already samples for its new stages
  (`~explore:true`).
- Cheaper alternative: stretch the hunter's best move to full length. It can
  lunge the wrong way when the two options nearly cancel out.

### 3. Teach the hider to block with boxes (problem 3)

1. **Freeze the hunter.** Add `--freeze-hunter` to `train.exe`: the hunter
   plays its network but isn't updated, so the hider has a fixed target. Use
   `blocks-waypoint` as the frozen hunter.
2. **Reward forced detours.** Each step, compare the hunter's path distance
   with blocks counted as obstacles against walls only. Use
   `Pathfind.build ~size (walls @ blocks)` vs `Pathfind.build ~size walls`,
   or `Pathfind.for_entity` on a world with no blocks. Pay the hider for the
   difference: that is exactly the detour its boxes cause. The existing path
   reward already pays it for any extra path distance (it is zero-sum), but
   it doesn't single out boxes.
3. **Drop the carry slowdown** as a new rule set in `Rules` (carry factor
   1.0), so old models still replay under their own rules.
4. **Start rounds next to boxes.** In `Spawn` (or a training-only wrapper),
   sometimes start the hider next to a box, or already holding one.
5. **Measure it.** Add a "forced detour" stat to `eval.exe` next to the
   carry and shield rates.

### 4. Only knowing where the hider is when the hunter can see it (problem 4)

- Line of sight: `Pathfind.clear` (with the hunter's body) or a point
  segment test like `Trainer.shielded` uses.
- `Strategy.S` has no memory, so the last-seen position has to live
  somewhere: either a strategy that keeps it in a closure (how
  `Trainer.best_player` builds a module), or a field in `World` per hunter.
- For the networks: when the hider is out of sight, show its *last-seen*
  position plus a "visible" flag. A plain MLP has no memory, so the input has
  to carry it. Point the V4 waypoint at the last-seen position too.
- After that, the hunter needs to learn to search, so expect it to need the
  path reward and more training.

### 5. Show it on the classic map

The flags already exist. Train under the current rules, not classic: the
classic hunter is slower and can never catch, however well it navigates.

```sh
dune exec bin/train.exe -- --map=classic --rules=current \
  --in=models/2026-11-27-2000-rounds-seed-42.txt --upgrade --waypoint \
  --path-shaping=0.5 --speed=inf --rounds=2000 --out=models/classic-waypoint.txt
```

Then add a showcase stage for it in `bin/showcase.ml`. The classic middle
wall is exactly where the old hunter got stuck, so it makes a good demo.

### 6. More than one hider or hunter

`Game` and `World` already handle any number of entities. What blocks it:

- `Trainer.play_ppo` raises unless there is exactly one of each.
- Observations only look at the closest opponent (`Ppo.observe`), and the
  rewards are written for one pair (`Trainer.path_potential` uses the first
  living hider and hunter).
- Strategies are matched to entities by list position.

### 7. Housekeeping

- **`diag/` is not committed.** It holds the checks behind the table above:
  stuck rate and where (`diag.ml`), heading and path-following on real games
  (`play.ml`), and win rates with noise (`noisy.ml`). Either commit it, or
  fold its numbers into `eval.exe` as extra stats (cleaner). Run with e.g.
  `dune build ./diag/diag.exe && ./_build/default/diag/diag.exe models/blocks-waypoint.txt`.
- **Coverage gaps worth a test** (found with bisect): the "no path" fallbacks
  in `Chase_strategy.direction`, `Ppo.waypoint` and `Trainer.path_potential`;
  `Pathfind.next_waypoint` when no point along the path is in straight reach;
  `Pathfind.build` with a map smaller than the entity, or a world with no
  walls.
- **Keeping coverage runnable:** add `(instrumentation (backend bisect_ppx))`
  to `lib/dune`, then
  `dune test --force --instrument-with bisect_ppx && bisect-ppx-report summary --per-file`.
- **Training speed:** `Pathfind` uses a `Set` as its priority queue and copies
  the wall grid each call. A binary heap, reusing one array, or only
  computing the path every few steps (with action repeat from 1a) would win
  back most of the 3.5x.
- **Run more than one seed** for anything that goes in the report or the
  showcase.

## Useful commands

```sh
dune test                                     # 313 tests
dune exec bin/eval.exe -- --ai=models/blocks-waypoint.txt --rounds=200
dune exec bin/eval.exe -- --rounds=100 --chase         # pathfinding hunter baseline
dune exec bin/showcase.exe
# continue training the current best model
dune exec bin/train.exe -- --in=models/blocks-waypoint.txt --path-shaping=0.5 \
  --speed=inf --rounds=2000 --out=models/blocks-waypoint-2.txt
```

`train.exe` keeps its window open after training until you close it (or
press Q). If you script it, wait for "training done" in its output and close
only that process.
