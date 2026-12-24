# Ashmoor — Design Document

## Concept

A first-person, open-ended RPG set on a volcanic moor. You are an outlander with a class you chose, a journal, and nobody telling you where to go next.

**Elevator pitch:** *Daggerfall's procedural depth and Morrowind's hand-built strangeness, in a cartridge small enough to read in an afternoon.*

Ashmoor is a spiritual successor, not a clone. It borrows the systems that made those games feel like places rather than levels and leaves out the scale that made them hard to finish building.

---

## Pillars

| Pillar | From | In Ashmoor |
|---|---|---|
| **You get better at what you do** | Both | Skills rise by use. Ten major or minor skill increases earn a level, which you take by resting; attributes grow faster when the skills they govern were practiced. |
| **The world is hand-made where it matters** | Morrowind | Towns, people, and quests are authored. Cinderfell is a single ASCII map, and Ilsa Marrow is a single dialogue table. |
| **The world is generated where it doesn't** | Daggerfall | Barrows and dungeons are seeded. The same seed always builds the same barrow, so runs can be shared and tests can replay them. |
| **Talk is a system, not a cutscene** | Morrowind | Conversation is a list of keyword topics. Topics unlock as you learn things, and asking about them can advance quests. |
| **The journal is the quest log** | Morrowind | Quests advance through stages, and each stage writes a dated journal entry. There are no quest markers; the journal says where to go. |
| **Odds, not reflexes** | Both | Every swing and spell is a roll against skill, attributes, and fatigue. Tired fighters miss more. |
| **Atmosphere over fidelity** | Daggerfall | It is a raycaster with procedural pixel textures, distance fog, ashfall, a volcano on the horizon, and torchlight in the barrows. |

---

## Current Slice

The first playable slice is one town, one quest, and one barrow:

1. **Title** — type an optional seed.
2. **Character creation** — choose Ashguard (blade and mail), Emberwright (fire and blade), or Moorrunner (speed and mending).
3. **Cinderfell** — a walled village under the volcano, with timbered houses and the hearth shrine at its center.
4. **The Ember Reliquary** — the hedge-priest Ilsa Marrow asks you to recover the shrine's ever-burning coal from Vel Aruun barrow, where her brother vanished.
5. **Vel Aruun Barrow** — a seeded dungeon of rooms and corridors, with barrow rats, the restless dead, gold, potions, and the barrow-wight Aruun guarding the reliquary in the deepest hall.
6. **Return** — bring the reliquary back for the reward. The quest finishes, and you can keep exploring.

### Systems

- **Attributes:** Strength, Intelligence, Willpower, Agility, Speed, Endurance, Personality, Luck. Starting values are 40, or 50 for the class's two favored attributes.
- **Skills:** Blade, Armor, Athletics, Destruction, Restoration. Majors start at 30 and minors at 20. Practice needed for the next point equals the current level, ×1.5 for minors.
  - Blade rises on a landed swing, Armor on a blow taken, Athletics with distance walked, and Destruction and Restoration on a successful cast.
- **Leveling:** 10 skill increases make you ready to level; resting raises the level. Choose three attributes; each gains ×1–×5 depending on how many increases its governed skills earned.
- **Derived stats:** Health starts at (Strength + Endurance) / 2 and grows by Endurance / 10 per level. Magicka equals Intelligence. Fatigue is Strength + Willpower + Agility + Endurance.
- **Combat:** hit chance = (15 + Blade + Agility/5 + Luck/10) × (0.75 + 0.5 × fatigue fraction) − foe defense, clamped to 5–95%. Armor absorbs damage as d²/(d + rating).
- **Magic:** *Cinder Dart* (Destruction, projectile) and *Mend Flesh* (Restoration, heal). Cast chance = (2 × skill + Willpower/5 + Luck/10 − cost) × fatigue term. A failed cast still costs magicka.
- **Rest:** eight hours, which restores health, magicka, and fatigue. You can't rest while enemies can see you.
- **Time:** the clock runs at 30× real time. Daylight changes the sky and wall lighting in town.
- **Automap:** cells within three tiles of where you've walked are remembered per world (`M`).

### Controls

| Key | Action |
|---|---|
| `W` `S` / `↑` `↓` | Walk forward and back |
| `A` `D` | Strafe |
| Mouse | Look, once captured: horizontal turns, vertical shifts the horizon |
| `←` `→` | Turn |
| Left click | Capture the mouse; strike once it is captured |
| `Space` | Strike |
| `F` / `H` | Cast Cinder Dart / Mend Flesh |
| `E` | Talk, take, open |
| `Q` | Drink a potion of mending |
| `R` | Rest |
| `J` / `C` / `M` | Journal / character sheet / automap |
| `Esc` | Release the mouse; when it is free, pause (and quit to the title from there) |

Opening a menu or a conversation also releases the mouse. Click again to look around afterward.

---

## Architecture

| Library | Responsibility |
|---|---|
| `(ashmoor rng)` | The seeded generator all gameplay randomness flows through |
| `(ashmoor world)` | Tile maps, the Cinderfell map, the dungeon generator, flood fill, automap memory |
| `(ashmoor raycast)` | DDA ray casting (perpendicular distances, faces, texture coordinates) and line of sight |
| `(ashmoor character)` | Attributes, skills, classes, use-based progress, and leveling |
| `(ashmoor combat)` | Hit, damage, armor, and spell formulas |
| `(ashmoor creature)` | Creature stats, wake-on-sight AI, and wall-sliding movement |
| `(ashmoor dialogue)` | Topics, quest stages, journal text, and word wrap |
| `(ashmoor game)` | The session state machine that ties it all together |

`main.scm` only reads input and draws: textured wall slices with distance fog, depth-tested billboard sprites painted from ASCII pixel art, the HUD, and the menus. Everything under `lib/` runs headless and is covered by tests.

---

## Roadmap

Ordered by how much each item adds to the feeling of a living world:

1. **Saves.** Write the seed, character, quest stages, and journal to `$HOME`, as `rogue-type` does for scores.
2. **More of Cinderfell.** A merchant (Personality and a Mercantile skill matter), an innkeeper with rumors, and a second quest that sends you somewhere other than down.
3. **Factions and reputation.** The shrine-keepers, the road wardens, and the ash-cult, with ranks, quest lines, and Personality-gated dialogue.
4. **The wilderness.** Seeded moorland chunks between hand-built sites, with Daggerfall-style travel time and random encounters.
5. **Equipment and loot.** Weapons with skill types, armor classes, and enchanted items found in seeded dungeons.
6. **Spellmaking.** Compose effects, magnitude, and area into your own spells at the shrine, priced by magicka cost.
7. **More dungeon grammar.** Multiple levels, locked doors and keys, traps, and themed barrows (flooded, collapsed, cult-held).
8. **Sound.** Footsteps, steel, the wind on the moor, and a low drone in the barrows, all via `km/play-tone`.

## Non-Goals

- Full 3D. The raycaster's limits (flat floors, one wall height per world) are part of the look.
- Real-time action combat. Rolls stay; timing only decides whether you're in reach.
- An enormous map. Every hand-built place should be worth visiting.
