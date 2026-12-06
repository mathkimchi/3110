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
# with options: (default 20 sec)
dune exec bin/main.exe -- --time=30
```

You play the hider with W/A/S/D or the arrow keys, against a greedy hunter.
To play against an AI trained by `train.exe` instead, give `--ai` a file saved
with `--out`. `--play` picks your side (default hider); the AI plays the other
side with its trained network, or greedily if the file has none for that side.
Playing does not need PyTorch.

```sh
# you hide from the trained hunter
dune exec bin/main.exe -- --ai=models/2026-11-27-2000-rounds-seed-42.txt
# you hunt the trained hider
dune exec bin/main.exe -- --ai=models/2026-11-27-2000-rounds-seed-42.txt --play=hunter
```

`models/2026-11-27-2000-rounds-seed-42.txt` is a trained hider and hunter
saved from a 2000-round run with `--seed=42`.

In the game, press R to restart the round and Q to quit.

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
