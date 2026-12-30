# Rogue Type

A horizontal bullet-hell roguelite for the [Komodo](../third_party/summa/komodo) engine, written in `summa/scheme`. See [DESIGN.md](DESIGN.md) for the design, including what is planned but not built yet.

## Run

From the repository root, after `git submodule update --init`:

```sh
bazel run //rogue-type
```

| Key                | Action                            |
| ------------------ | --------------------------------- |
| WASD / arrows      | Move; navigate the shop           |
| Space / Z          | Shoot; buy in the shop            |
| X                  | Launch or recall pod; leave shop  |
| Escape             | Back to the menu; leave shop; quit from the menu |
| Digits / Backspace | Edit the seed on the menu         |
| Enter / Space      | Start a run                       |
| D                  | Start the daily challenge (UTC)   |
| ~                  | Open or close the [Scheme console](../README.md#the--console) |

The top 50 scores are kept in `~/.rogue-type-scores.scm`.

## Test

```sh
bazel test //rogue-type:all
```

`bazel run //rogue-type -- --headless --replay "$PWD/rogue-type/tests/smoke.dron" --frames 180 --capture /tmp/rogue-type.png` plays recorded inputs without a window and saves the last frame. A headless run that ends in a game over also writes to the score file.

## Layout

```
main.scm          # Cartridge: input and drawing
lib/rogue-type/   # Game rules, with no engine calls (game.sld is the state machine)
tests/            # One test per *_test.scm, plus the replay for the smoke test
```

## License

[MIT No Attribution (MIT-0)](LICENSE)
