# Installing and running Hide and Seek

These steps take you from a fresh download to playing the game. Run every
command from the **project root** (the folder with `dune-project` in it)
unless a step says otherwise.

## Supported systems

- **Operating systems:** macOS and Linux (Ubuntu/Debian). The game opens a
  window, so it needs a desktop; on Windows, use WSL2 with WSLg.
- **OCaml:** 5.3.0 (other 5.x versions should work).
- **Tested setup:** macOS 14.5 on Apple Silicon (arm64), opam 2, OCaml
  5.3.0, dune 3.24.2, raylib 2.2.2, ounit2 2.2.7.

## 1. Create a fresh opam switch and install the OCaml packages

```sh
opam switch create hideseek 5.3.0
eval $(opam env --switch=hideseek)
opam install dune raylib ounit2
```

`raylib` compiles the raylib C library, so the install can take a few
minutes. On macOS nothing else is needed. On Linux, opam asks to install the
system packages raylib needs; say yes. If it doesn't, install them yourself
and re-run `opam install raylib`:

```sh
sudo apt install pkg-config libx11-dev libxrandr-dev libxinerama-dev \
  libxcursor-dev libxi-dev libgl1-mesa-dev
```

## 2. Optional: Python, for training only

Playing the game, `eval.exe` and `showcase.exe` don't need Python. Only
training (`train.exe`) does, because it runs the neural network updates in
PyTorch (`python/ppo_torch.py`). The easiest way is to install
[uv](https://docs.astral.sh/uv/):

```sh
brew install uv                                   # macOS
curl -LsSf https://astral.sh/uv/install.sh | sh   # Linux
```

With uv installed, the first training run downloads CPU-only PyTorch by
itself. Without uv, the programs run `python3`, which then needs
`python3 -m pip install torch numpy` (Python 3.10 or newer). No accounts,
keys or other external services are used.

## 3. Get the data and assets

Nothing to download: the pictures (`assets/`) and the trained models
(`models/`) are part of the submission.

## 4. Build and test

```sh
dune build
dune test
```

`dune test` should end with `OK`. Without PyTorch, it skips the 11 PyTorch
tests and prints `skipping the PyTorch tests: ...` first; that is expected,
and the other tests still run.

## 5. Try it

### Play the game

```sh
dune exec bin/main.exe
```

A window opens on a menu. Click the **cactus** tile (or press A) to play
the hider, pick **blocks-waypoint** under OPPONENT, leave MAP on **Auto**,
pick **20 s** under TIME, and press Enter (or click the start button).

- You are the cactus. Move with W/A/S/D or the arrow keys, and hold Space
  next to a sand block to carry it.
- The camel is a trained hunter that paths around walls to reach you.
- You win if you survive until the timer reaches 0; you lose if the camel
  touches you. The result is shown in the window.
- Keys: **P** pauses, **R** restarts the round, **M** goes back to the
  menu, **H** shows help. Close the window to quit.

### Score a trained model without a window

```sh
dune exec bin/eval.exe -- --ai=models/blocks-waypoint.txt --rounds=10
```

This plays 10 rounds of the trained hider against the trained hunter in a
few seconds and prints a summary. Expect the hunter to win almost every
round (for example `hiders won 0/10`), with lines on how long the hider
survived and how much it used blocks.

### Watch the models improve

```sh
dune exec bin/showcase.exe
```

This plays each saved model in the order it was trained, with a caption
explaining what changed. The menu's **Watch the AI learn (W)** button opens
the same showcase.

### Train (needs step 2)

```sh
dune exec bin/train.exe -- --rounds=50 --speed=5
```

This trains a new hider network and a new hunter network against each
other for 50 rounds, in a window at 5x speed. The buttons in the top bar change the speed (max runs as fast as
possible), and the panel on the left graphs the hunter and hider win rates
per batch.

## Troubleshooting

- **Plain colored squares instead of pictures, no models in the menu, or
  `not found (run from the repo root)`:** the programs load `assets/`,
  `models/` and `python/` by relative path, so run them from the project
  root.
- **`it needs Python with torch`:** only `train.exe` needs this; see step 2.
  `--python=CMD` picks the Python to use.
- **Linux on Wayland, no window appears:** run `xwayland-satellite :1`, then
  `DISPLAY=:1 dune exec bin/main.exe`.
