# arcade

Playable games showcase by [ExoKomodo](https://github.com/exokomodo) — featuring [`rogue-type`](rogue-type/) and [`komodo-demo`](komodo-demo/) built on the unified `komodo` engine in [exokomodo/summa](https://github.com/exokomodo/summa).

## Games

### [`komodo-demo`](komodo-demo/)

**Star Dodger** — a seeded retro arcade cartridge written in `summa/scheme` for the unified `komodo` (`km_*`) SDL3 GPU engine, featuring parallax starfields, meteor waves, immediate-mode UI controls, and headless deterministic replay.

- **Cartridge:** [`komodo-demo/main.scm`](komodo-demo/main.scm)
- **Guide:** [`komodo-demo/README.md`](komodo-demo/README.md)

### [`rogue-type`](rogue-type/)

A horizontal bullet-hell roguelite written in Lua with [LÖVE2D](https://love2d.org/). Built around seeded runs, sector bosses, a between-wave scrap shop, a detachable *R-Type*-inspired Force Pod, and a visual/tonal arc that escalates from bright arcade action into Lovecraftian horror.

- **Design document:** [`rogue-type/DESIGN.md`](rogue-type/DESIGN.md)
- **Source & tests:** [`rogue-type/src/`](rogue-type/src/), [`rogue-type/tests/`](rogue-type/tests/)
- **License:** [`rogue-type/LICENSE`](rogue-type/LICENSE) (MIT No Attribution / MIT-0)

Refer to [`rogue-type/DESIGN.md`](rogue-type/DESIGN.md) and the commands below for `rogue-type` details.

#### Running `rogue-type`

Prerequisites: [LÖVE2D](https://love2d.org/) 11.x+ (plus [LuaRocks](https://luarocks.org/), [Luacheck](https://github.com/mpeterv/luacheck), and [Busted](https://olivinelabs.com/busted/) for linting and tests).

```bash
cd rogue-type
make run
```

Additional development targets in [`rogue-type/Makefile`](rogue-type/Makefile):

```bash
cd rogue-type
make setup   # Install love, luarocks, luacheck, and busted
make test    # Run busted tests
make check   # Lint Lua source with luacheck
make build   # Package into build/game.love
```

## Future Games

Upcoming titles in this showcase will be built on the unified `komodo` game engine developed in [exokomodo/summa](https://github.com/exokomodo/summa).

## License

Code in this repository is licensed under [MIT No Attribution (MIT-0)](LICENSE) (`Copyright 2026 ExoKomodo`). Original non-code assets and documentation are dedicated to the public domain under `CC0-1.0`.
