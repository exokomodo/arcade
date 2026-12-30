# arcade

Playable games showcase by [ExoKomodo](https://github.com/exokomodo) — featuring [`ashmoor`](ashmoor/), [`rogue-type`](rogue-type/), and [`komodo-demo`](komodo-demo/) built on the unified `komodo` engine in [exokomodo/summa](https://github.com/exokomodo/summa).

## Setup

The engine is vendored as a git submodule in [`third_party/summa`](third_party/summa) and built from source, so the only prerequisite is [Bazelisk](https://github.com/bazelbuild/bazelisk). On Linux, SDL3 also needs the X11, Wayland, and audio headers listed in [`.github/workflows/ci.yml`](.github/workflows/ci.yml).

```bash
git clone --recurse-submodules https://github.com/exokomodo/arcade.git
cd arcade
# In an existing clone: git submodule update --init

bazel run //ashmoor
bazel run //rogue-type
bazel run -c opt //kaiju
bazel run //komodo-demo
bazel test //...
```

## The ~ console

Press `~` in any game to pause it and open a Scheme console. What you type runs inside the game, so it can read and change anything in the game's `main.scm`: in `ashmoor`, `(character-gold-set! (game-character game) 500)` makes you rich. `(help)` lists the rest, and `~` or `Esc` closes it.

Games can also import `(komodo world)` and `(komodo editor)`, the engine's map file and in-game map editor. `(editor)` opens a game's editor once it has one. The engine's [`DOCS.md`](third_party/summa/komodo/DOCS.md) covers both.

## Games

### [`ashmoor`](ashmoor/)

A first-person RPG on a volcanic moor and a spiritual successor to *Daggerfall* and *Morrowind*. Skills rise by use, levels come from resting, conversation uses keyword topics, quests advance through a journal, and barrows are seeded and generated. It's rendered by a textured raycaster written in `summa/scheme`.

- **Design document:** [`ashmoor/DESIGN.md`](ashmoor/DESIGN.md)
- **Cartridge:** [`ashmoor/main.scm`](ashmoor/main.scm), with game rules in [`ashmoor/lib/ashmoor/`](ashmoor/lib/ashmoor/)
- **Tests:** [`ashmoor/tests/`](ashmoor/tests/)
- **Guide:** [`ashmoor/README.md`](ashmoor/README.md)

### [`kaiju`](kaiju/) (prototype)

Hatch two stories tall, eat a town, and grow until you can jump off the planet. An early prototype of the game planned in [#4](https://github.com/exokomodo/arcade/issues/4): a small round planet you can walk all the way around, seen from a tilted overhead camera.

- **Cartridge:** [`kaiju/main.scm`](kaiju/main.scm), with the planet and movement math in [`kaiju/lib/kaiju/`](kaiju/lib/kaiju/)
- **Tests:** [`kaiju/tests/`](kaiju/tests/)
- **Guide:** [`kaiju/README.md`](kaiju/README.md)

### [`komodo-demo`](komodo-demo/)

**Star Dodger** — a seeded retro arcade cartridge written in `summa/scheme` for the unified `komodo` (`km_*`) SDL3 GPU engine, featuring parallax starfields, meteor waves, immediate-mode UI controls, and headless deterministic replay.

- **Cartridge:** [`komodo-demo/main.scm`](komodo-demo/main.scm)
- **Guide:** [`komodo-demo/README.md`](komodo-demo/README.md)

### [`rogue-type`](rogue-type/)

A horizontal bullet-hell roguelite written in `summa/scheme` for Komodo. Built around seeded runs, sector bosses, a between-wave scrap shop, a detachable *R-Type*-inspired Force Pod, and a visual/tonal arc that escalates from bright arcade action into Lovecraftian horror.

- **Design document:** [`rogue-type/DESIGN.md`](rogue-type/DESIGN.md)
- **Cartridge:** [`rogue-type/main.scm`](rogue-type/main.scm), with game rules in [`rogue-type/lib/rogue-type/`](rogue-type/lib/rogue-type/)
- **Tests:** [`rogue-type/tests/`](rogue-type/tests/)
- **Guide:** [`rogue-type/README.md`](rogue-type/README.md)
- **License:** [`rogue-type/LICENSE`](rogue-type/LICENSE) (MIT No Attribution / MIT-0)

## Future Games

Upcoming titles in this showcase will be built on the unified `komodo` game engine developed in [exokomodo/summa](https://github.com/exokomodo/summa).

## License

Code in this repository is licensed under [MIT No Attribution (MIT-0)](LICENSE) (`Copyright 2026 ExoKomodo`). Original non-code assets and documentation are dedicated to the public domain under `CC0-1.0`.
