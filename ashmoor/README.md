# Ashmoor

A first-person RPG on a volcanic moor, written in `summa/scheme` for the Komodo engine. It's a spiritual successor to *The Elder Scrolls II: Daggerfall* and *III: Morrowind*: skills improve by use, quests advance through a journal, conversation uses keyword topics, and dungeons are seeded and procedurally generated.

See [`DESIGN.md`](DESIGN.md) for the pillars, systems, and roadmap.

## Play

```bash
bazel run //ashmoor
```

Type an optional seed on the title screen, then build your outlander across three columns: **Class** (6 presets), **Race** (5 weird moor lineages), and **Birthsign** (6 trade-off constellations). Default selection remains **Ashguard / Ashlander / The Wanderer**.

In Cinderfell, seek out **Ilsa Marrow** (north, *The Ember Reliquary*), **Orlo the Bone-Graft** (west, grafting bench & weapon shop), **Mirella the Odd-Broker** (east, mending potions & odd rumors), and **Brother Barnaby** (by the shrine, falling stars & cosmic lore).

### Features

- **Directional & Charged Combat:** Attacks select `Chop` (standing), `Thrust` (moving forward/back), or `Slash` (strafing). Hold `Space` or Left Click to charge damage and stamina, or tap for a quick strike. Block incoming blows with `B` or Right Click.
- **Lovecraftian Bestiary & Organ Harvesting:** Vel Aruun Barrow spawns Gulp-Hounds, Chitin-Stalkers, Lantern-Maws, Mire-Shoggoths, Sunken Thralls, Pale Choirists, Ocular Sentinels, and The Hollow Choir alongside the Barrow-Wight. Press `E` near slain corpses to harvest organs.
- **Organ-Forged Living Weapons:** Bring harvested hilts, edges, and catalysts to Orlo to graft custom living weapons (or buy weapons with marks). First-person view renders your equipped weapon directly from its modular pixel-art rows—a `gaping-maw` hilt literally clamps onto the blade in its toothed gullet—and living traits (`leech`, `bleed`, `true-sight`, `siphon`, `caustic`, `whisper`) fire on hit.
- **Whimsical Spellbook:** *Cinder Dart*, *Gulp-Bile Bolt*, *Mend Flesh*, *Icarian Vault*, *Mark*, *Recall*, *Detect Horrors*, *Whisper-Veil*, and *Maddening Murmur*.
- **Responsive Fullscreen Layout:** The raycaster, z-buffer, horizon, first-person weapon, automap, HUD, and menus dynamically scale to the active window size while preserving exact `960x540` geometry for deterministic smoke testing.

### Controls

| Key | Action |
|---|---|
| `W` `S` / `↑` `↓` | Walk forward and back (in menus: move selection) |
| `A` `D` | Strafe (in chargen/graft: switch column or cycle part) |
| `←` `→` / Mouse | Turn & look (click once to capture mouse) |
| `Space` / Left Click | Tap to swing, or hold to charge directional strike |
| `B` / Right Click | Block incoming strikes |
| `1`–`9` / `[` `]` | Select active spell |
| `F` / `H` | Cast active spell / quick-cast *Mend Flesh* |
| `E` | Talk, take loot, harvest corpse, enter door/stairs |
| `X` | Cycle equipped weapons |
| `Q` | Drink a potion of mending |
| `R` | Rest (8 hours; triggers level-up when ready) |
| `M` / `J` / `C` | Automap / journal / character sheet |
| `Tab` | Switch tabs in Orlo's Bench & Shop (or close menus) |
| `Esc` | Release mouse; pause / close panel |

## Test

```bash
bazel test //ashmoor/...
```

Every library under [`lib/ashmoor/`](lib/ashmoor/) has a headless test in [`tests/`](tests/). `game_test` exercises the quest, directional combat, organ harvesting, grafting, weapon shopping, whimsical spells, and townsfolk through the game API, and `smoke_test` replays [`tests/smoke.dron`](tests/smoke.dron) twice and requires identical frames.