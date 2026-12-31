# Ashmoor — Design Document

## Concept

A first-person, whimsical Lovecraftian RPG set on a volcanic moor. You are an outlander beneath drifting cinders with a weird ancestry, a dubious birthsign, a living weapon stitched from things that used to blink, and nobody telling you where to go next.

**Elevator pitch:** *Daggerfall's modular procedural crypts, Morrowind's deep character builds and absurd spells, and Lovecraftian organ-forging — in a cartridge small enough to read in an afternoon.*

Ashmoor is strange, tactile, and slightly dry-humored rather than grimdark. It keeps the systems that made old-school first-person RPGs feel like lived-in places, swaps sterile loot tables for wet anatomy you can bolt onto a hilt, and leaves out the sprawl that made those games hard to finish building.

---

## Pillars

| Pillar | Inspiration | In Ashmoor |
|---|---|---|
| **You get better at what you do** | Daggerfall / Morrowind | Seventeen skills rise by use across Combat, Magic, and Stealth. Ten major or minor skill increases earn a level, taken by resting; attributes gain ×1–×5 multipliers from their governed skills. |
| **Modular tiled crypts** | `into-the-crypt` / Daggerfall | Seeded dungeons are assembled from authored 7×7 room templates with typed N/E/S/W connector sockets (`arch`, `narrow`, `sanctum`, `none`), 90° rotations, neighbor-shape rules, BFS expansion, loop links, clean boundary sealing, and a boss sanctum at max depth — guaranteeing 100% flood-fill reachability. |
| **Directional & charged combat** | Morrowind | Movement selects your strike (`chop`, `slash`, `thrust`); holding to charge scales damage across the weapon's directional range and raises fatigue cost. Weapon skill classes, Block, and heavy-hit Stagger reward positioning and timing while odds still run through skill and fatigue rolls. |
| **Organ-forged living weapons** | Lovecraftian whimsy | Slain horrors yield harvestable organs that can be grafted into modular weapons — for example, a sword whose hilt is an open toothed creature mouth (`gaping-maw`) with the blade protruding wetly from its gullet — complete with living traits and modular 16×24 first-person sprites. |
| **Deep, peculiar character builds** | Morrowind | Choose from 5 weird races, 6 trade-off birthsigns, 17 skills, and 6 preset classes — or assemble a custom class with your own majors, minors, favored attributes, and specialization. |
| **Whimsical magic & spellmaking** | Morrowind | Cast classics reimagined for the ash moors (*Icarian Vault*, *Mark*/*Recall*, *Detect Horrors*, *Whisper-Veil*, *Maddening Murmur*, *Unlatch*, *Beckon Hand*, *Feather-Stride*), or compose multi-effect custom spells priced by magicka cost and gold value. |
| **Hand-built town, talk & journal** | Morrowind | Cinderfell is authored on a single ASCII map with eccentric townsfolk, keyword-topic dialogue, joinable factions, and a dated journal. The only quest markers are the automap diamonds on faction quest shrines. |
| **Persistent atomic saves** | Old-school RPGs | Versioned s-expression saves (`$HOME/.ashmoor-save.scm`) preserve seed, position, character build, inventory, organs, grafted weapons, Mark tether, quest stage, and journal using staged `.tmp` write, read-back verification, and graceful `#f` fallback. |
| **Atmosphere over fidelity** | Daggerfall | A crisp raycaster with procedural pixel textures, distance fog, falling ash, a smoking volcano on the horizon, and flickering torchlight inside the crypts. |

---

## Systems

### Modular Tiled Crypts (`(ashmoor crypt)`, `(ashmoor world)`)

The old random box-and-corridor generator is replaced by an `into-the-crypt`-style modular room assembler:

- **7×7 authored templates:** 16 handcrafted room templates covering entrances, corridors, pillars, chambers, junctions, vaults, shrines, and the sanctum.
- **Typed connector sockets:** Every cardinal wall face declares a socket (`arch`, `narrow`, `sanctum`, or `none`) plus accepted neighbor room shapes.
- **90° rotations:** Templates rotate cleanly in 90° increments, keeping socket directions and room layouts aligned.
- **BFS expansion & loops:** Starting from the entrance room, rooms snap onto open sockets in breadth-first order. Occasional loop links connect adjacent compatible rooms so crypts twist back on themselves instead of forming sterile trees.
- **Clean boundary sealing & sanctum:** Unconnected boundary exits are sealed with solid stone/moss walls. The deepest room from the entrance becomes the **Grand Reliquary Sanctum**, and flood-fill checks guarantee 100% reachability across every carved floor cell.
- **Determinism:** The same seed always produces the same layout, placements, and boss room, so runs can be shared and replayed in headless tests.

### Character Creation & Leveling (`(ashmoor character)`)

- **Attributes (8):** Strength, Intelligence, Willpower, Agility, Speed, Endurance, Personality, Luck. Base values start at 40 (+10 for the class's two favored attributes), adjusted by race and birthsign modifiers.
- **Weird Races (5):**
  - **Ashlander** — balanced moor-folk (`ash-lungs`: +25% fatigue regeneration outside the crypt).
  - **Tide-Born** — amphibious gill-folk (+10 Agility/Willpower, −10 Endurance; `water-breath`, `cold-resistance`).
  - **Hollow-Kin** — pale flute-ribbed husks (+10 Intelligence/Personality, −10 Strength; `spell-absorption`: 25% chance to turn magical or trap damage into that much magicka).
  - **Spore-Folk** — mycelial wanderers (+10 Endurance/Willpower, −10 Speed; `slow-regen`; `poison-resistance`: half damage from bile, ichor, and caustic potions; `fire-weakness`: +25% fire damage, such as the Ocular Sentinel's searing gaze).
  - **Lantern-Child** — moth-eyed barrow-dreamers (+10 Speed/Luck, −10 Personality; `dark-sight`: crypt darkness falls off half as fast and traps are noticed from 3.5 tiles instead of 2.5; `jump-bonus`).
- **Trade-Off Birthsigns (6):**
  - **The Wanderer** — unremarkable sky, no hidden tether.
  - **The Hungry Star** — 3× max magicka, stunted magicka (no passive regeneration).
  - **The Leap-Frog** — +25 Acrobatics, +5 Speed, absurd jump height; fragile knees on landing.
  - **The Sunken Bell** — +15 Endurance and `spell-resistance` (−40% magical and trap damage); lead-footed (−10 Speed).
  - **The Whisperer** — +15 Personality, +15 Illusion, +15 Mercantile; soft hands (−10 Blunt, −10 Armor).
  - **The Cinder-Moth** — +10 Speed, +15 Destruction, fast attacks and `fire-power` (+25% fire spell damage); −10 Endurance, −10 starting HP, and a bright aura that betrays stealth.
- **Skills (17 across 3 specializations):**
  - *Combat:* Blade, Armor, Athletics, Blunt, Spear, Block.
  - *Magic:* Destruction, Restoration, Alteration, Illusion, Mysticism, Alchemy, Grafting.
  - *Stealth:* Short-Blade, Marksman, Acrobatics, Mercantile.
  - Majors start at 30, minors at 20, miscellaneous at 5 (adjusted by birthsign). Practice needed for the next point equals current level (×1.5 for minors).
- **Classes (6 presets + custom builder):**
  - **Ashguard** — road warden (Blade, Armor, Athletics / Restoration, Destruction; Strength, Endurance).
  - **Emberwright** — cinder battlemage (Destruction, Blade, Restoration / Armor, Athletics; Intelligence, Willpower).
  - **Moorrunner** — pilgrim scout (Athletics, Restoration, Blade / Destruction, Armor; Agility, Speed).
  - **Graft-Surgeon** — barrow-barber and organ-smith (Grafting, Short-Blade, Alchemy / Restoration, Mysticism; Intelligence, Agility).
  - **Choir-Breaker** — bell-hammering heretic (Blunt, Illusion, Destruction / Block, Alteration; Willpower, Personality).
  - **Tide-Pilgrim** — salt-cloaked pike wanderer (Spear, Alteration, Acrobatics / Marksman, Mercantile; Agility, Willpower).
  - **Custom Class:** `make-custom-class` validates distinct major/minor skills, two distinct favored attributes, and an inferred or chosen specialization. The chargen creator asks for exactly three majors and two minors.
- **Derived stats & leveling:** Health starts at (Strength + Endurance) / 2 (plus birthsign health modifier) and grows by Endurance / 10 per level. Magicka is Intelligence × birthsign multiplier. Fatigue is Strength + Willpower + Agility + Endurance. Ten major/minor increases ready a level-up on rest, letting you raise three attributes with ×1–×5 multipliers (Luck stays ×1).

### Directional & Charged Combat (`(ashmoor combat)`)

- **Movement-driven strikes (`strike-kind`):** Strafe for a **slash**, step forward or back for a **thrust**, or stand/pivot for a **chop**. Each weapon defines separate `chop`, `slash`, and `thrust` damage ranges (e.g., spears favor thrusts, maces favor chops, mandibles tear on slashes).
- **Bows:** Marksman weapons loose an arrow along the facing at 11–18 tiles/s, scaled by charge. The arrow carries its weapon and charge, and on contact makes the same hit, thrust damage, stagger, and living trait rolls as a melee strike. A miss spends the arrow.
- **Hold-to-charge windup:** Charging interpolates between the minimum and maximum of the chosen directional range (`weapon-damage`), scales fatigue spent (`charge-fatigue`), and combines with Strength and a small jitter roll.
- **Skill classes & odds:** Hit chance (`weapon-hit-chance`) rolls against the equipped weapon's governing skill (`blade`, `short-blade`, `blunt`, `spear`, or `marksman`), Agility, Luck, fatigue fraction, and living weapon traits like `true-sight` (+8%). Armor absorbs damage as d² / (d + rating).
- **Block & Stagger:** `block-chance` deflects incoming blows using Block (falling back to Armor where needed), Agility, Luck, shield bonus, and fatigue. Heavy hits dealing at least 25% of a target's max HP trigger **Stagger** (`stagger-hit?`), interrupting enemy windup telegraphs.

### Lovecraftian Bestiary & Organ Harvesting (`(ashmoor creature)`)

Legacy barrow foes live alongside eldritch crypt denizens, each with telegraphed windup durations, stagger timers, wake-on-sight AI, and one-time corpse harvesting (`creature-harvest!` / `creature-harvested?`):

| Creature | Drops | Role |
|---|---|---|
| Barrow Rat / Restless Dead | `rib-knuckle` / `rib-spine` | Legacy crypt vermin and ash-barrow bones |
| Aruun the Barrow-Wight | `rib-spine`, `hollow-bell` | Chieftain boss of Vel Aruun |
| Gulp-Hound | `gaping-maw` | Fast lunging hound with hinged jaws |
| Chitin-Stalker | `serrated-mandible`, `chitin-shard` | Armored insectile ambush hunter |
| Lantern-Maw | `gaping-maw`, `ichor-sac` | Luring gullet-beast glowing in fog |
| Mire-Shoggoth | `ichor-sac`, `coiled-tendril` | Heavy caustic horror with long reach |
| Sunken Thrall | `rib-knuckle`, `coiled-tendril` | Drowned servant dragging salt-rotted bone |
| Pale Choirist | `whispering-tendril`, `hollow-bell` | Humming stalker that unnerves travelers |
| Ocular Sentinel | `vitreous-eye`, `chitin-shard` | Unblinking watcher with sweeping reach |
| The Hollow Choir | `gaping-maw`, `vitreous-eye`, `hollow-bell` | Multi-organ sanctum apex horror |

Some horrors have a special attack with its own windup and cooldown. All need line of sight, and Stagger interrupts any of them. `creature-update!` still returns `#t` only when a melee strike or pounce lands; `creature-event` reports the other specials for `(ashmoor game)` to resolve. A raised guard can block every one. A frenzied horror can still pounce, but does not spit, gaze, or sing.

| Special | Horrors | Starts at | Effect |
|---|---|---|---|
| Pounce | Gulp-Hound | 2.0–4.0 tiles | Crouches, then dashes at where you stood |
| Caustic bile | Lantern-Maw, Mire-Shoggoth | 2.5–6.5 tiles | Glob at 5 tiles/s; light damage, then three 1-damage burns unless blocked |
| Gaze orb | Ocular Sentinel | 2.5–7.0 tiles | Slow orb at 3.5 tiles/s; ignores armor and drains 25 fatigue |
| Discordant hymn | Pale Choirist, The Hollow Choir | within 3.0 tiles | Hurts, shakes, and shoves a player in line of sight within 3.5 tiles, ignoring armor |

### Organ-Forged Weapons (`(ashmoor weapons)`)

Weapons are assembled from a base chassis (`longsword`, `dirk`, `mace`, `staff`, `spear`, `bow`) and three modular part slots:

- **Hilts:** `gaping-maw` (open toothed creature mouth whose jaws clamp the tang, with the blade emerging wetly from its gullet; `leech`), `coiled-tendril` (`siphon`), `rib-knuckle` (`bleed`), and mundane `brass-shrine`.
- **Edges:** `serrated-mandible` (`bleed`), `rib-spine` (`bleed`), `chitin-shard` (`caustic`), and mundane `ash-iron`.
- **Catalysts:** `vitreous-eye` (`true-sight`), `ichor-sac` (`caustic`), `whispering-tendril` (`whisper`), `hollow-bell` (`siphon`, `whisper`), and `none`.
- **Grafting & sprites:** `graft-weapon` merges directional damage ranges, reach, speed, weight, value, and unique living traits (`leech`, `bleed`, `true-sight`, `siphon`, `caustic`, `whisper`). `weapon-sprite-rows` composes modular 16×24 ASCII pixel-art sprites matching the shared palette so a Gulp-Hilt Mandible Blade actually renders with teeth and jaws in first person. Optional frame arguments pick a second frame for the hilt and catalyst; `game-weapon-frames` chooses them from the swing, leech, and target state.
- **Staves:** An equipped staff takes 15% off spell magicka cost (rounded down, minimum 1), which also raises cast chance. The HUD and spellbook show the adjusted numbers.
- **Shop & starting kit:** Begins with the plain `Ash-Iron Longsword`; eccentric stock includes the `Whaler's Bone Spear`, `Maw-Hilt Dirk`, `Iron-Claw Mace`, `Ocular Ash-Staff`, `Chitin Longblade`, `Gulp-Hilt Mandible Blade`, and `Sinew Shortbow`.

### Whimsical Magic & Spellmaking (`(ashmoor magic)`)

Five schools (`destruction`, `restoration`, `alteration`, `illusion`, `mysticism`), three ranges (`self`, `touch`, `target`), and 13 composable effects power 12 preset spells:

- **Combat & survival:** *Cinder Dart* (fire damage), *Gulp-Bile Bolt* (lingering bile rot), *Mend Flesh* (restore health), *Feather-Stride* (feather + fortify speed).
- **Classic whimsical Morrowind utility:** *Icarian Vault* (absurd Tarhiel-grade jump boost; landing arrangements sold separately), *Mark* & *Recall* (pin and snap back to a tether sigil across moor and crypt), *Detect Horrors* (sense beasts through stone), *Whisper-Veil* (chameleon ash-static), *Maddening Murmur* (frenzy: a foe turns on its nearest neighbor), *Unlatch* (open locks), *Beckon Hand* (telekinesis).
- **Spellmaking:** `craft-custom-spell` weaves 1–8 validated effects into a bespoke spell, automatically determining dominant school, widest range, balanced magicka cost, and gold value. Cast chance scales with school skill, Willpower, Luck, spell cost, and fatigue. Brother Barnaby sells spells of up to 4 effects at a Deep-Watchers barter price; they are saved under `spells` in the character record.
- **Casting:** every effect of a spell executes, in order.
  - *Duration* is seconds (Illusion skill stretches frenzy by up to 4). Damage and healing apply their magnitude at once and again each further second.
  - *Self* applies to the caster. *Touch* reaches the creature in front of you. *Target* reaches across the room; fire and poison at this range share one projectile.
  - Healing and buffs at touch or target range land on a creature if one is there, and otherwise settle on the caster.
  - *Magnitude* sets damage, healing, jump height, sensing range (tiles), stealth, reach, unlock power, weight lifted, and Speed points gained.

### Cinderfell Townsfolk & Factions

The walled village beneath the volcano expands beyond a single shrine-keeper into a small cast of eccentrics and three joinable factions (planned integration across #66 and #72):

- **Ilsa Marrow** — hedge-priest tending the Hearth Shrine and the Ember Reliquary quest.
- **Orlo** — the grafting smith who bolts harvested creature organs onto your hilts, tangs, and pommels (and gossips fondly about teeth).
- **Mirella** — the odd-broker dealing in curios, potions, gear, and Mercantile bargains.
- **Barnaby** — the stargazer cataloging birthsigns, bad omens, and custom spellcraft notes.
- **Factions:**
  - **Hearth-Keepers** — shrine wardens protecting the living coal and keeping the dead quiet.
  - **Graft-Guild** — barrow-barbers and organ-forgers pushing weapon anatomy past polite limits.
  - **Deep-Watchers** — watchers of the sunken bell, eyes, and creeping choir beneath the moor.

Dialogue stays keyword-topic based with Personality/reputation-gated lines, and quest stages append dated entries to the journal. A conversation is a scrolling transcript. Hearing a keyword teaches its topic, which is saved and then offered by everyone who knows it; services and quest actions are always listed.

**Persuasion, haggling, and trainers (`(ashmoor game_social)`).** A person's disposition is their faction's view of the player (Mirella has none), Personality, and a personal *liking* from -100 to 100. Saves keep liking as the optional character key `dispositions`.

| Approach | Chance to work | Works | Fails |
|---|---|---|---|
| Admire | 30 + Personality/2 + Mercantile/2 - liking | +5 | -5 |
| Taunt | the same, ignoring liking | -10 | 0 |
| Bribe 10 / 100 marks | Admire's, +10 / +40 | +8 / +25, and the marks are spent | -5, and the marks are kept |

- **Haggling:** the chance to take an offer is Mercantile + disposition - 4 for each percent it strays from the asking price. Nobody sells for less than an item's base value or pays more than it, so buying and reselling never profits. A refusal costs 3 liking. Orlo's weapons, armor, and purchases and Mirella's potions can be haggled over; Barnaby's spells have fixed prices.
- **Trainers:** a lesson raises a skill by one and takes two hours. Its base value is four marks per current level, priced like any other purchase.

| Trainer | Teaches, up to level |
|---|---|
| Ilsa | Restoration 50, Block 40, Blade 35 |
| Orlo | Grafting 60, Short Blade 45, Blunt 40 |
| Mirella | Mercantile 60, Alchemy 55, Illusion 40 |
| Barnaby | Mysticism 60, Alteration 50, Destruction 45 |

The Hearth Shrine in the square grants **Hearth's Warmth** once every 12 in-game hours: it clears trap statuses and alchemy side effects, refills health and fatigue (and magicka, unless `stunted-magicka`), and raises a ward of +5 armor for 90 seconds, or +12 for 240 seconds once the Ember Reliquary is back. Saves keep the hour of the last blessing as the optional character key `blessed-at`. Windows glow from dusk to dawn, and townsfolk sway in the picture only: the game's positions never change.

Each of the six faction quests has a shrine in Vel Aruun Barrow: *The Cold Brazier* and *The Gilded Maw* at depth 1, *The Unquiet Bell* and *The Salt Lantern* at depth 2, *The Living Hilt* and *The Drowned Choir* at depth 3. A shrine's cell is fixed by the seed; it glows in the world and shows as a cyan and gold diamond on the automap from acceptance until the player burns, spares, or harvests what is there. The choice is final and moves the quest to stage 20; reporting to the faction's townsperson pays the reward and moves it to stage 30. Saves store an unreported choice as quest code 21–23 (burn, spare, harvest), and a finished quest as 31–33.

### Persistent Atomic Saves (`(ashmoor save)`)

Saves live at `$HOME/.ashmoor-save.scm` (or `#f` if `$HOME` is unset) as a versioned, strictly validated s-expression envelope (`save-version` = 2):

```scheme
(ashmoor-save
  (version 2)
  (seed <nonneg-int>)
  (location <symbol-or-nonempty-string>)
  (x <nonneg-real>) (y <nonneg-real>) (angle <finite-real>) (hours <nonneg-real>)
  (character <race/birthsign/class/level/attributes/skills/increases/vitals/gold/custom spells/factions>)
  (inventory <items>)
  (organs <organ-id . count alist>)
  (weapons <grafted and standard weapon records>)
  (mark <#f or (location x y angle [depth])>)
  (quest-stage <nonneg-int>)
  (journal <(hours . text) entries>)
  (kills <nonneg-int>) (potions <nonneg-int>) (reliquary? <boolean>)
  (crypts <(depth . delta) alist, depths 1-3>))
```

- **Crypt deltas:** crypts regenerate from the seed, so each built level saves only what changed: `slain` creatures (index, corpse position, harvested), `opened` locks, `traps` (detected, disarmed, triggered), revealed `secrets`, the `items` still on the floor, and the `explored` automap as run lengths. Living creatures return to their posts at full health.
- **Exact potions and growth:** brewed potions save their full recipe results, and characters save the skill increases that drive level-up multipliers.
- **Version 1 files:** these still load and are written back as version 2. Their crypts are generated afresh, their potions are recomputed at the character's current alchemy skill, and their increases are estimated from skills gained since creation.

- **Safe write staging:** `summa`'s R7RS `(scheme file)` provides `file-exists?`, `delete-file`, and `call-with-{input,output}-file` (without `rename-file`). `write-save-file!` validates and serializes the payload in memory, writes it to `<path>.tmp`, reads `<path>.tmp` back to verify integrity, replaces `<path>` only after verification succeeds, and cleans up `<path>.tmp`.
- **Fail-safe reads:** `read-save-file` and `sexp->save` catch errors and reject missing, empty, truncated, trailing-garbage, wrong-version, duplicate/missing/unknown-key, or out-of-range files by returning `#f` without crashing.

---

## Controls

| Key / Input | Action |
|---|---|
| `W` `S` / `↑` `↓` | Walk forward / back (also picks **thrust**) |
| `A` `D` | Strafe (also picks **slash**) |
| Mouse / `←` `→` | Look (once mouse is captured) / turn |
| Left click / `Space` | Capture mouse; tap or hold-to-charge directional strike (`chop` / `slash` / `thrust`) |
| Left click *(in menus)* | Choose rows, tabs, arrows, and buttons, or a colored keyword in a reply |
| Hover / double-click / drag *(in inventory)* | Compare an item with what is worn / equip, unequip, or drink it / move it onto or off the paper doll |
| Scroll wheel / `[` `]` | Previous / next spell; in menus the wheel scrolls long lists |
| Right click / `B` *(planned)* | Raise shield / Block |
| `F` / `H` *(+ quick-slots)* | Cast spells (*Cinder Dart* / *Mend Flesh* and expanded spellbook) |
| `E` | Talk, take, open, or harvest fallen creatures |
| `Q` | Drink a potion of mending |
| `R` | Rest (8 hours; restores stats and triggers level-up if ready) |
| `J` / `C` / `M` | Journal / character sheet / automap |
| `F5` / `F9` *(planned)* | Quick-save / quick-load via `(ashmoor save)` |
| `Esc` | Release mouse; when free, open pause menu |

Opening a menu or conversation releases the mouse automatically, and closing it resumes mouse look. After `Esc` releases the mouse, click inside the view to recapture look.

---

## Architecture

| Library | Responsibility |
|---|---|
| `(ashmoor rng)` | Seeded PRNG driving deterministic gameplay and dungeon generation |
| `(ashmoor crypt)` | Modular 7×7 room templates, typed N/E/S/W sockets, 90° rotations, BFS assembly, loops, sealing, and sanctum placement |
| `(ashmoor world)` | Tile maps, Cinderfell ASCII layout, `generate-dungeon` wrapper over `(ashmoor crypt)`, flood fill, and automap memory |
| `(ashmoor raycast)` | DDA ray casting (perpendicular distances, faces, texture coordinates) and line of sight |
| `(ashmoor lighting)` | Perspective floor bands, deterministic wall sconce placement, and light pools that walls block |
| `(ashmoor character)` | 5 races, 6 birthsigns, 17 skills, 6 preset classes, custom class builder, use-based progress, and leveling |
| `(ashmoor magic)` | 13 spell effects, 12 whimsical Morrowind-style spells, cast odds, and custom spellmaking |
| `(ashmoor weapons)` | Organ parts, living traits, directional weapon profiles, `graft-weapon`, catalog, and modular 16×24 ASCII weapon sprites |
| `(ashmoor combat)` | Directional `chop`/`slash`/`thrust`, charge scaling, hit/damage/armor rolls, Block, and Stagger |
| `(ashmoor creature)` | Legacy + Lovecraftian bestiary, windup telegraphs, stagger timers, organ harvest tables, and wall-sliding AI |
| `(ashmoor creature_art)` | Walk, attack, hurt, and corpse pixel art for every creature |
| `(ashmoor dialogue)` | Keyword topics, quest stages, journal entries, and word wrapping |
| `(ashmoor save)` | Versioned s-expression save schema, strict validation, and staged `$HOME/.ashmoor-save.scm` I/O |
| `(ashmoor game_crypt)` | Crypt level record, tier creature and loot scaling, and seeded lock, trap, secret, and quest site placement |
| `(ashmoor game_state)` | Mutable session record, its accessors, and helpers shared by the `game` libraries |
| `(ashmoor game_trade)` | Prices, shops, inventory, organ alchemy, spellmaking, grafting, and their menu keys |
| `(ashmoor game_save)` | Encodes and restores sessions as `(ashmoor save)` data |
| `(ashmoor game)` | Session state machine tying all headless rules together, and the one public interface to the `game_*` libraries |
| `(ashmoor menu)` | Menu layout shared by rendering and mouse hit-testing |

`main.scm` handles input and rendering only: textured wall slices, perspective floor bands, sconce light pools, distance fog, depth-tested billboard sprites, first-person weapon rendering, HUD, and menus. Everything under `lib/ashmoor/` runs headless and is covered by tests under `ashmoor/tests/`.

---

## Roadmap

Aligned with Epic #56:

1. **Core libraries (complete / in flight):**
   - Modular 7×7 tiled crypt generator in `(ashmoor crypt)` (#57)
   - Directional & charged combat, Block, and Stagger in `(ashmoor combat)` (#58)
   - Lovecraftian bestiary, windups, stagger, and corpse harvesting in `(ashmoor creature)` (#59)
   - Organ-forged weapons and modular first-person sprites in `(ashmoor weapons)` (#60)
   - Deep character builds (races, birthsigns, 17 skills, custom classes) in `(ashmoor character)` (#62)
   - Whimsical Morrowind spellbook and spellmaking in `(ashmoor magic)` (#64)
   - Persistent atomic save schema & I/O library in `(ashmoor save)` (#74)
   - Overhauled design documentation (#77)
2. **Gameplay & HUD integration (#66):** Wire modular crypts, directional charged strikes, corpse harvesting, organ-forged weapon rendering, eccentric townsfolk (Orlo, Mirella, Barnaby), spellbook casting, and save/load hooks into `(ashmoor game)` and `main.scm`.
3. **Inventory, equipment & alchemy (#68):** Full inventory/equipment slots, armor classes (light/medium/heavy/chitin), and organ-brewing alchemy with weird side effects.
4. **Deeper crypt interaction (#70):** Locked doors/keys (paired with *Unlatch*), loot chests, eldritch pressure/eye traps, secret illusion walls, and multi-level descending crypt tiers.
5. **Factions & branching quests (#72):** Joinable Hearth-Keepers, Graft-Guild, and Deep-Watchers with ranks, reputation-gated topics, and branching quests across Cinderfell and the crypts.
6. **Procedural audio & crypt atmosphere (#75):** Wet swings, maw chomps, eldritch hums, footsteps, and spell chimes via `km/play-tone`, plus deeper fog and torch flicker tuning.
7. **Responsive fullscreen layout (#76):** Replace fixed 960×540 coordinates in `main.scm` with responsive scaling matching the window size.

---

## Non-Goals

- Full 3D geometry. The raycaster's flat floors and crisp pixel textures are part of the identity.
- Pure twitch action. Positioning, direction, and windup charge matter, while hits, blocks, and casts stay rooted in RPG rolls and fatigue.
- An empty, continent-sized map. Every hand-built corner of Cinderfell and every 7×7 crypt tile should earn its space.
