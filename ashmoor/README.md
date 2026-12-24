# Ashmoor

A first-person RPG on a volcanic moor, written in `summa/scheme` for the Komodo engine. It's a spiritual successor to *The Elder Scrolls II: Daggerfall* and *III: Morrowind*: skills improve by use, quests advance through a journal, conversation uses keyword topics, and dungeons are seeded and procedurally generated.

See [`DESIGN.md`](DESIGN.md) for the pillars, systems, and roadmap.

## Play

```bash
bazel run //ashmoor
```

Type an optional seed on the title screen, pick a class, and find Ilsa Marrow in the north of Cinderfell. Click to capture the mouse and look around, and press `Esc` to release it. `J` opens your journal, `C` your character sheet, and `M` the automap. The full controls are in the [design document](DESIGN.md#controls).

## Test

```bash
bazel test //ashmoor/...
```

Every library under [`lib/ashmoor/`](lib/ashmoor/) has a headless test in [`tests/`](tests/). `game_test` plays the whole quest through the game API, and `smoke_test` replays [`tests/smoke.dron`](tests/smoke.dron) twice and requires identical frames.
