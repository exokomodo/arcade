# arcade

Playable games showcase by [ExoKomodo](https://github.com/exokomodo) — featuring [`ashmoor`](ashmoor/), [`rogue-type`](rogue-type/), and [`komodo-demo`](komodo-demo/) built on the unified `komodo` engine in [exokomodo/summa](https://github.com/exokomodo/summa).

## Setup

The engine is vendored as a git submodule in [`third_party/summa`](third_party/summa) and built from source, so the only prerequisite is [Bazelisk](https://github.com/bazelbuild/bazelisk). On Linux, SDL3 also needs the X11, Wayland, and audio headers listed in [`.github/workflows/ci.yml`](.github/workflows/ci.yml).

```bash
git clone --recurse-submodules https://github.com/exokomodo/arcade.git
cd arcade
# In an existing clone: git submodule update --init

bazel run -c opt //ashmoor
bazel run //rogue-type
bazel run -c opt //kaiju
bazel run //komodo-demo
bazel test //...
```

## Console

In every game, the `~` key (left of 1) pauses the game and opens a console that runs Scheme inside it. `~` or Escape closes it. Type `(help)` for the commands. `(editor)` opens the game's own tools, such as Ashmoor's [world editor](ashmoor/README.md#edit-the-outdoors) or Kaiju's [dev menu](kaiju/README.md#dev-menu-editor), or says that the game has none. See [the engine's guide](third_party/summa/komodo/DOCS.md#console) for the rest.

Any cartridge can import `(komodo world)` and `(komodo editor)`: they are built into `komodo` and need no `lib_paths`.

## Games

### [`ashmoor`](ashmoor/)

A first-person RPG on a volcanic moor and a spiritual successor to *Daggerfall* and *Morrowind*. Skills rise by use, levels come from resting, conversation uses keyword topics, quests advance through a journal, and barrows are generated from a seed, then edited by hand. It's rendered by a textured raycaster written in `summa/scheme`.

- **Design document:** [`ashmoor/DESIGN.md`](ashmoor/DESIGN.md)
- **Cartridge:** [`ashmoor/main.scm`](ashmoor/main.scm), with game rules in [`ashmoor/lib/ashmoor/`](ashmoor/lib/ashmoor/)
- **Tests:** [`ashmoor/tests/`](ashmoor/tests/)
- **Guide:** [`ashmoor/README.md`](ashmoor/README.md)

### [`kaiju`](kaiju/) (prototype)

Hatch the size of a man, eat a town, and grow until you can jump off the planet. An early prototype of the game that is being remade in [#208](https://github.com/exokomodo/arcade/issues/208): a round planet you can walk all the way around, seen from behind the kaiju.

- **Design document:** [`kaiju/DESIGN.md`](kaiju/DESIGN.md)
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
