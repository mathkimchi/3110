# 3110

Team 3: The HALK

- Alvin Lyuh (akl93)
- Leo Mazur (lgm59)
- Amanda Zhu (az565)
- Helena Zhang (hxz3)
- Kyle Fan (kf446)

## Run instructions

To play the game, run:

```sh
dune exec bin/main.exe
```

The window opens on a menu, drawn over a faded preview of the chosen map.
Click a button in each row, then **Start** (or press Enter):

- **You play**: Hider or Hunter. You move with W/A/S/D or the arrow keys.
- **Opponent**: the greedy AI, or one of the models in `models/` saved by
  `train.exe --out` (marked "(classic)" if it is from before blocks). The
  model plays the other side with its trained network, or greedily if the
  file has none for that side. A file that cannot be loaded shows its error
  in the menu. Playing does not need PyTorch.
- **Map**: Auto, Blocks or Classic. Auto picks the classic map for a model
  from before blocks, otherwise the block map.
- **Time**: how long the hider must survive: 20, 60 or 100 seconds.

In the game, the STATS panel shows the opponent. Press R to restart the
round, P to pause or resume, M to go back to the menu, and Q to quit.
Press H, in the menu or the game, to show or hide the help: how to play and
every key. The round does not move while the help shows.

The block map has four sand-colored **blocks**, one in each quadrant. As
the hider, hold **Space** next to a block (within 4 units) to grab it: it
moves with you as a shield while you keep Space held, and you move at 0.85x
speed. Let go of Space to drop it. Blocks stop hunters, but only touching
the hider's own body catches it. The classic map is the original map
without blocks.

`models/2026-11-27-2000-rounds-seed-42.txt` is a trained hider and hunter
saved from a 2000-round run with `--seed=42`, from before blocks.
`models/blocks-rebalance-ppo-vs-ppo.txt` and `models/blocks-throttle.txt`
are trained on the block map (see "How the game evolved" below), and
`models/blocks-waypoint.txt` also sees the walls and the shortest path to its
opponent, so its hunter goes around walls. `models/blocks-smooth.txt` is
the same trained further to move smoothly and to stop hovering next to the
hider (see below); it is the best opponent so far. The menu calls these
five "Lv 1: First AI (classic)", "Lv 2: Runner", "Lv 3: Speed control",
"Lv 4: Pathfinder" and "Lv 5: Smartest (newest)", from the oldest and
least trained to the newest, after "Greedy (no training)"; any other model
file is listed after them by its file name. The menu
lists only the files directly in `models/`; the models and checkpoints the
showcase plays are in `models/history/`. Models
from before blocks (V1, 4 inputs) cannot see blocks or grab, which is why
Auto plays them on the classic map. Models trained on the block map (V2,
7 inputs; V3, 15 with wall sensors; V4, 18 with the path) play the block
map.

The game version from before blocks is tagged `v1-classic`.

The flags `--time=SECONDS`, `--ai=FILE` (any model file, also outside
`models/`), `--play=hider|hunter` and `--map=blocks|classic` are optional;
they only set what the menu starts with. `--noise=X` (default 0.5) sets
how much of its training noise a model opponent plays with; 0 is its single
best move every time.

```sh
dune exec bin/main.exe -- --ai=models/2026-11-27-2000-rounds-seed-42.txt --play=hunter
```

To run the trainer, run:

```sh
dune exec bin/train.exe
# default rounds is 100, default --time is 100 seconds per round
dune exec bin/train.exe -- --rounds=100 --time=100 --seed=1
```

The hider is rewarded for every step it stays alive, so its return is
`1 - 0.5^(seconds survived / 20)`. After each update the trainer prints the
average survival time of the batch and each network's losses.

The map looks the same mirrored left-right or top-bottom, so each update also
penalizes the networks for treating a position differently from its mirror
images (`Ppo.symmetry_coef`, 0 turns it off). The printed asymmetry is how
far they still are from symmetric; it should fall toward 0 as training goes.

By default both sides are trained with PPO. The games and the networks'
forward pass run in OCaml, but each update (backprop and Adam) runs in
PyTorch: `train.exe` starts `python/ppo_torch.py` once and sends it the
samples. Run it from the repo root. With [uv](https://docs.astral.sh/uv/)
installed nothing else is needed; the first run downloads CPU torch into
uv's cache. Without uv it runs `python3`, which then needs torch
(`pip install torch numpy`); `--python=CMD` picks another command, e.g.
`--python=.venv/bin/python`. Tests that need torch are skipped when it is
missing.

Pick who plays each side, how often the networks update, and where to save
or load them:

```sh
# train only the hider, against the greedy hunter, updating every 10 rounds
dune exec bin/train.exe -- --hunter=greedy --batch=10 --out=nn.txt
# keep training from a saved file
dune exec bin/train.exe -- --in=nn.txt --out=nn.txt
```

Without `--out` nothing is saved. The file holds the seed and the networks of
the sides that were PPO. `--out` and `--in` need at least one PPO side.

`--map` picks the map to train on: `blocks` (the default) or `classic`. On the
block map, fresh networks are V2: they also see the closest block and
whether they carry one, and the hider's policy has a third output, the
chance to grab. `--upgrade` turns the V1 networks it loads into V2 networks
whose best moves are exactly the old ones (their exploration noise starts
over, so they try new moves on the new map), so training continues from
there instead of from scratch. `--hider-in` and `--hunter-in` take one
side's network from a different file than `--in`:

```sh
# teach the old hider about blocks, against the greedy hunter first
dune exec bin/train.exe -- --in=models/2026-11-27-2000-rounds-seed-42.txt \
  --upgrade --hunter=greedy --speed=inf --rounds=1000 --out=blocks.txt
# then both sides: that hider, and the old hunter upgraded
dune exec bin/train.exe -- --hider-in=blocks.txt \
  --hunter-in=models/2026-11-27-2000-rounds-seed-42.txt --upgrade \
  --speed=inf --rounds=1000 --out=blocks2.txt
```

`--shield-bonus=X` pays the hider `X` times its usual survival reward extra
(and takes it from the hunter) for every step a block lies across the line
between them, to reward hiding behind blocks and carrying them as shields.
`--jitter=X` (off by default) takes up to `X` times the survival reward
from a side for each step where it changed direction twice in a row, the
most for a back-and-forth reversal; `0.05` is a suggested value.
`--rays` gives the networks wall sensors (V3): 8 rays from the agent's
center report how far it is to the nearest wall or block in each compass
direction, so a network can learn to go around walls instead of into them.
The network sees sums and differences of the rays rather than the rays
themselves, so mirroring the map still only flips signs (see
`Ppo.ray_features`). Fresh networks are then V3; with `--upgrade`, loaded V1
and V2 networks become V3 networks that play exactly as before until they
learn to use the new inputs:

```sh
dune exec bin/train.exe -- --in=models/blocks-throttle.txt --upgrade --rays \
  --speed=inf --rounds=2000 --out=models/history/blocks-rays.txt
```

`--path-shaping=X` (off by default; `0.5` is a suggested value) rewards the
hunter each step it gets closer to the hider *going around walls and
blocks*, and takes the same from the hider. It is potential-based shaping
(Ng et al., 1999): the potential is minus the path distance, so over a
round the rewards add up to how much closer the hunter got, and which
strategy is best does not change; it just gives the hunter a signal for
walking around a wall instead of pushing into it. Finding the path every
step makes training about 3.5x slower.

```sh
dune exec bin/train.exe -- --in=models/history/blocks-rays.txt --rays --path-shaping=0.5 \
  --speed=inf --rounds=2000 --out=models/history/blocks-path-shaping.txt
```

Rays and the path reward alone were not enough: the hunter still got
wedged in corners. `--waypoint` (V4) also shows each network which way the
shortest path to its opponent starts and how long it is (see
`Ppo.observe_v4`); the network still decides how to move. With it the
hunter follows the path around walls and stops getting stuck:

```sh
dune exec bin/train.exe -- --in=models/history/blocks-path-shaping.txt --upgrade \
  --waypoint --path-shaping=0.5 --speed=inf --rounds=2000 --out=models/blocks-waypoint.txt
```

The waypoint hunter navigated, but both sides jiggled (each picked a fresh
direction 20 times a second, with fresh random noise on top) and the hunter
hovered next to the hider instead of catching it. Two flags smooth that:
`--repeat=N` makes each side decide only every N steps of 0.05 s and keep
moving the same way in between (it is saved with the model, so the game
plays it at the same rate; old models decide every step), and
`--noise-halflife=S` lets the exploration noise drift from one decision to
the next, forgetting half of itself every S game seconds, so exploring
sweeps instead of shaking. Deciding less often also makes training about
twice as fast.

```sh
dune exec bin/train.exe -- --in=models/blocks-waypoint.txt --path-shaping=0.5 \
  --repeat=4 --noise-halflife=0.5 --batch=20 --rounds=4000 --seed=31 \
  --speed=inf --out=models/blocks-smooth.txt
```

| model (100 rounds, best moves) | hunter slow near the hider | hider reverses | hider wins |
|---|---|---|---|
| `blocks-waypoint.txt` | 76% of steps | 12.5% of moves | 18% (both mostly stand still) |
| `blocks-smooth.txt` | 0.1% | 4.6% | 3% |

In `main.exe`, a model opponent plays with half the exploration noise it
trained with (drifting, as above) rather than its single best move, so it is
less predictable; `--noise=X` changes the fraction and `--noise=0` plays the
best move.

For teaching the hider to use blocks, `--detour-bonus=X` pays it extra
survival reward for the detour its blocks force on the hunter (the
hunter's path to it around walls and blocks, minus around walls only; see
`Trainer.forced_detour`), and `--freeze-hunter` keeps the hunter's network
fixed so the hider trains against a set opponent.

`Pathfind` finds shortest paths around walls and blocks on a grid of the
places an entity fits, and `Chase_strategy` is a hunter that follows them
(it always knows where the hider is, so it is a baseline, not a fair
opponent). `eval.exe --chase` plays it on any side the model has no network
for.

`--encourage-holding` rewires a loaded hider so that once it holds a block it
tends to keep holding it. `--checkpoint-every=N` also saves every N rounds,
and every batch is logged as a CSV row (`--log=FILE`). To score a saved model
without training it:

```sh
dune exec bin/eval.exe -- --ai=models/blocks-throttle.txt --rounds=100
```

It reports wins, survival, block use (carrying, shielding and the detours
blocks force on the hunter) and how smoothly each side moves (speed,
reversals, and how often the hunter dawdles near the hider). `--noise=X`
plays the networks with `X` times their exploration noise instead of their
best moves, and `--repeat=N` overrides how often they decide.

The rules changed as the project went on, and `--rules` (for `train.exe`
and `eval.exe`) picks which to play by:

| `--rules` | hunter speed | hider speed | carrying | short moves |
|---|---|---|---|---|
| `classic` (to Dec 6) | 90 | 120 | 0.6x | full speed |
| `rebalanced` (Dec 6) | 126 | 120 | 0.85x | full speed |
| `current` (default) | 126 | 120 | 0.85x | proportionally slower |
| `boxes` (Dec 6) | 126 | 120 | 1x | proportionally slower |
| `fair` (Dec 6) | 122 | 120 | 1x | proportionally slower |

The showcase plays the newest stages under `fair`; the earlier ones keep
the rules they were trained under.

## How the game evolved

`showcase.exe` plays our models in the order we made them, each on its map
and under the rules it trained with, with a caption saying what changed:
first the classic map learned from scratch (checkpoints after 0, 250 and
2000 rounds), then each stage of the block map, up to the hunter learning
to find its way around walls.

Open it from the game's menu with "Watch the AI learn (W)" (M goes back
to the menu), or on its own:

```sh
dune exec bin/showcase.exe
```

Each stage plays 3 rounds and then moves on to the next; A turns that off
to stay on one stage. Click a numbered button along the bottom to jump to a
stage (hover over one to see its title), or use Right/N and Left/P. R
starts a new round. Like the trainer, the buttons in the top bar (or `>`
and `<`, or 1-4) set the speed: 1x, 5x, 20x or max. Q quits. Stages whose
model file is missing are skipped. The classic checkpoints come from:

```sh
dune exec bin/train.exe -- --map=classic --rules=classic --rounds=2000 \
  --seed=42 --speed=inf --checkpoint-every=250 --out=models/history/classic.txt
```

The trainer shows each round in a window. `--speed` sets how many game
seconds pass per real second (default 1); `--speed=0` or `--speed=inf` runs
as fast as possible. While it runs, click the **1x 5x 20x max** buttons at
the top of the window, or press `>` and `<`, to change the speed.

The STATS panel graphs who won each batch of `--batch` rounds: hunters in
red, hiders in green, oldest batch on the left. Closing the window (or
pressing Q) during training quits right away without saving. When training
ends, the results are saved first and the window stays open on the last
round and the final graph until you close it.

```sh
dune exec bin/train.exe -- --speed=5
dune exec bin/train.exe -- --speed=inf --rounds=1000 --out=nn.txt
```

On wayland, you might need to run:

```sh
xwayland-satellite :1
DISPLAY=:1 dune exec bin/main.exe
```

## Coding Practices

Work on a new branch for each feature, named `date-feature` (ex: 2026-11-20-update-coding-practices).

For changes made with AI, start commit message with `[AI]`.
