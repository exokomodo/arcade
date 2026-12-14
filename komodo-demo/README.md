# komodo-demo (Star Dodger)

Playable retro arcade showcase cartridge built on the unified **Komodo** (`km_*`) engine from [exokomodo/summa](https://github.com/exokomodo/summa).

## Highlights

- Written in pure `summa/scheme` targeting the Love2D/Raylib-style `km/*` API (`km-init`, `km-update`, `km-draw`).
- Deterministic seeded starfield and meteor waves (`km/rand`, `km/rand-range`, `--seed`).
- Immediate-mode UI HUD (`km/ui-begin-panel`, `km/ui-checkbox`, `km/ui-button`) and live SPIR-V shader compilation (`km/compile-spirv`).
- Runs windowed on SDL3 GPU or deterministically headless with frame capture.

## Run with Komodo

From a built `exokomodo/summa` checkout:

```sh
# Interactive SDL3 GPU window
bazel run //komodo:komodo -- run /path/to/arcade/komodo-demo/main.scm

# Headless deterministic verification + PNG capture
bazel run //komodo:komodo -- run /path/to/arcade/komodo-demo/main.scm \
  --headless --seed 7 --frames 30 --capture /tmp/star_dodger.png --dump-dron
```

Controls: `W`/`A`/`S`/`D`, arrow keys, or left-click drag on the playfield.
