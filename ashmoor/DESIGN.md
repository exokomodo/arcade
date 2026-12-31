# Ashmoor — Design Document

## Concept

A first-person, whimsical Lovecraftian RPG set on a volcanic moor. You are an outlander beneath drifting cinders with a weird ancestry, a dubious birthsign, a living weapon stitched from things that used to blink, and nobody telling you where to go next.

**Elevator pitch:** *Morrowind's open world, deep character builds, and absurd spells, Daggerfall's modular crypts, and Lovecraftian organ-forging.*

Ashmoor is strange, tactile, and slightly dry-humored rather than grimdark. It keeps the systems that made old-school first-person RPGs feel like lived-in places, and swaps sterile loot tables for wet anatomy you can bolt onto a hilt.

Ashmoor should feel and play like *Morrowind*. It has 26 settlements, 110 dungeons, and more than 500 people in ten regions as far as the sea. The [roadmap](#roadmap) lists the issues that built it.

---

## Pillars

| Pillar | Inspiration | In Ashmoor |
|---|---|---|
| **An open moor to wander** | Morrowind | One continuous outdoor map at least the size of Morrowind's island, with settlements, landmarks, and many dungeons. No quest, level, or key gates it. |
| **You get better at what you do** | Daggerfall / Morrowind | Eighteen skills rise by use across Combat, Magic, and Stealth. Ten major or minor skill increases earn a level, taken by resting; attributes gain ×1–×5 multipliers from their governed skills. |
| **Modular tiled crypts** | `into-the-crypt` / Daggerfall | Seeded dungeons are assembled from authored 7×7 room templates with typed N/E/S/W connector sockets (`arch`, `narrow`, `sanctum`, `none`), 90° rotations, neighbor-shape rules, BFS expansion, loop links, clean boundary sealing, and a boss sanctum at max depth — guaranteeing 100% flood-fill reachability. |
| **Directional & charged combat** | Morrowind | Movement selects your strike (`chop`, `slash`, `thrust`); holding to charge scales damage across the weapon's directional range and raises fatigue cost. Weapon skill classes, Block, and heavy-hit Stagger reward positioning and timing while odds still run through skill and fatigue rolls. |
| **Organ-forged living weapons** | Lovecraftian whimsy | Slain horrors yield harvestable organs that can be grafted into modular weapons — for example, a sword whose hilt is an open toothed creature mouth (`gaping-maw`) with the blade protruding wetly from its gullet — complete with living traits and modular 16×24 first-person sprites. |
| **Deep, peculiar character builds** | Morrowind | Choose from 10 weird races, 6 trade-off birthsigns, 18 skills, and 6 preset classes — or assemble a custom class with your own majors, minors, favored attributes, and specialization. |
| **Whimsical magic & spellmaking** | Morrowind | Cast classics reimagined for the ash moors (*Icarian Vault*, *Mark*/*Recall*, *Detect Horrors*, *Whisper-Veil*, *Maddening Murmur*, *Unlatch*, *Beckon Hand*, *Feather-Stride*), or compose multi-effect custom spells priced by magicka cost and gold value. |
| **Hand-built town, talk & journal** | Morrowind | Cinderfell is authored on a single ASCII map with eccentric townsfolk, keyword-topic dialogue, joinable factions, and a dated journal. Quests are given as spoken directions, with no markers on the map. |
| **Persistent atomic saves** | Old-school RPGs | Versioned s-expression saves (`$HOME/.ashmoor-save.scm`) preserve seed, position, character build, inventory, organs, grafted weapons, Mark tether, quest stage, and journal using staged `.tmp` write, read-back verification, and graceful `#f` fallback. |
| **Atmosphere over fidelity** | Daggerfall | A crisp raycaster with procedural pixel textures, distance fog, falling ash, a smoking volcano on the horizon, and flickering torchlight inside the crypts. |

---

## Systems

### The Open Moor

The moor is one continuous map of 2,560×2,560 tiles at 2 m each, about 26 square kilometers, with the sea around it. It is all one location, `(cinderfell . 0)`. The first region, 256×256 tiles with Cinderfell, seven landmarks, sixteen small places, and the doors to nine dungeons, was laid out by hand. The rest was generated, and is the same for every player.

- **Regions:** ten, listed in [`maps/regions.dron`](maps/regions.dron), each with its own ground, stone, cliffs, landmarks, creatures, and danger. Four of them are parts of a larger one (`:within`), and take their land from it alone. They mix in patches where they meet. Names are placeholders.
- **Generator:** `bazel run -c opt //ashmoor:generate -- <seed>` makes the land from that list. Then it builds what the list says is there: settlements, the ways into dungeons, and small places. What fills the land is picked with random numbers of its own, so changing it never moves a road or a cliff. A number in place of a list of settlements or dungeons only leaves room, and marks it with a `site` entity that only the editor shows. Roads join every settlement to Cinderfell and go around cliffs and lava. Everything can be walked to.
- **Stops:** no road goes on for 64 tiles without a landmark, a settlement, a dungeon door, or a stop: a small place that is a camp, shrine, well, cairn, hut, or forge, with a name and a few things to take. The list gives their pictures and what they hold.
- **Finds:** from any dry ground, something worth finding is within a minute's walk, or 180 tiles: a settlement, a landmark, a dungeon, a stop, or a find. Those are 14 more kinds of small place, such as a grave, a garden, or a door with no house, and are put wherever there would be nothing else.
- **Lairs:** 60 in each of the six larger regions, away from roads, landmarks, and settlements, with up to `:pack` creatures in each.
- **Edits stay:** the generator records what it made in `maps/moor-generated.dronb`. On the next run, whatever differs from that was changed by hand and is left alone, as are the hand-made areas in the list.
- **Lava:** it burns whoever stands in it, and for a moment after. Fire resistance helps. Creatures and people do not mind it yet.
- **Landmarks:** each differs from the others in height and stone, and shows from the road at least 12 tiles off. The screen names the settlement, landmark, or small place one stands at, and otherwise the region.
- **Small places:** a `wayside` in the world file is a camp, ruin, shrine, ring of stones, lone house, or cache with something to take, read, fight, or talk to. Coming to one, or to a landmark, says so once and marks it on the map. Places not yet found are not marked.
- **Plants:** five kinds are carried, sold, and brewed as organs are, but are weaker. A gathered plant grows back after 72 in-game hours.
- **Travelers:** `townsfolk` placed outside every settlement count as `abroad` in `(ashmoor lines)`. They give the way to the nearest small places and landmarks from where they stand, and pass on what is said of one.
- **Hours:** outdoors the dead sleep from 6:00 to 20:00 and hunters that go by sight sleep through the night (`sleeps-at?` in `(ashmoor creature)`). A sleeper stays at its post, and notices only what comes within 3 tiles or wakes it.
- **Rough nights:** a rest outside a settlement has a 30% chance to end after 1 to 6 hours, healing in proportion. If a creature that is awake lives within 20 tiles, it has walked over.
- **Signposts:** they stand by the road, and `E` reads the places they name and the direction of each. Nothing is added to the map.
- **Wild creatures:** each has a post in the world file. It gives up a chase 16 tiles from there (`roam` in `(ashmoor creature)`) and walks home. None live near town or a landmark, and none appear out of nowhere.
- **Danger by region:** danger depends on the place and never on the player's level. A region's `:danger`, from 1 to 3, follows from what lives there. Anyone can be asked about dangerous places, and names the regions at 3 and the nearest dungeon whose bottom is as bad as Vel Aruun's. Signs warn on every road into those regions and at the doors of those dungeons.
- **Settlements:** 26, from hamlets of a dozen people to three cities. Cinderfell, Hushwick, and Brinehook are built by hand. A row for each of the others says who lives there, who rules and from which house, which guilds have halls, what is sold and taught, which weapons its graft bench has, and what people say of it. Every building can be entered, somebody lives in it, and what is inside is theirs. All have a guard and a signpost.
- **Finding the way:** quests are given as spoken directions using roads and landmarks, and the journal records those words. Nothing marks the destination on the map. `directions_test` checks every turn against the map, so moving a landmark or road can fail it.
- **Paid travel:** anyone with the `travel` service takes the player to each other settlement where someone else has it, so a new settlement joins by getting one such person. Ten have one, among them every city. A trip takes an hour for every 150 tiles in a straight line, rounded up, and costs a mark for every 20 before bargaining. They refuse whom they would not trade with.

| Settlement | Size | Region | Mostly | Ruler | Guild halls | Services |
|---|---|---|---|---|---|---|
| Cinderfell | town | The Cinder Moor | one of every people | nobody, on paper | all three | all |
| Gatherash | town | The Cinder Moor | ashlanders | Reeve Halda Stook | Hearth-Keepers | potions, graft bench |
| Kettle Cross | hamlet | The Cinder Moor | ashlanders | Old Mother Kettle | none | potions |
| Brickwarden | town | The Cinder Moor | kiln-born | Overseer Sill Hardfire | Graft-Guild | graft bench, brewing, travel |
| Low Tarn | hamlet | The Cinder Moor | spore-folk | Elder Capwell | none | brewing |
| Last Kettle | town | The Burn | kiln-born | Warden Ember Joss | Deep-Watchers | graft bench, potions, travel |
| Glassford | hamlet | The Glass Flats | lantern-children | Glazier Lune Wickward | none | spellmaking |
| Farrowmere | hamlet | The Grey Acres | harkeners | Deacon Hush | none | potions |
| Tithe End | hamlet | The Grey Acres | hollow-kin | Bailiff Corm Rattle | none | graft bench |
| Candlewick | town | The Grey Acres | lantern-children | Mother Tallow Bright | Hearth-Keepers | spellmaking, potions |
| Pallor | city | The Grey Acres | hollow-kin | Archdeacon Vane Hollowell | Deep-Watchers, Hearth-Keepers | graft bench, potions, brewing, spellmaking, travel |
| Crookwell | hamlet | The High Stones | marsh-lopers | Headman Lorn Halfacre | none | travel |
| High Cairn | city | Heatherback | quarry-kin | The Standing King | Hearth-Keepers, Graft-Guild | graft bench, potions, brewing, spellmaking, travel |
| Thistledown | hamlet | The High Stones | thornbacks | Goodwife Bramble Teasel | none | brewing |
| Fallow Drum | town | Heatherback | harkeners | The Drummer | Deep-Watchers | potions, spellmaking |
| Hushwick | hamlet | Heatherback | harkeners | whoever is quietest | Hearth-Keepers, Deep-Watchers | potions, brewing, spellmaking, travel |
| Stiltmarket | town | Loper's Mire | marsh-lopers | Bargemaster Long Edrik | Graft-Guild | graft bench, brewing, travel |
| Sump | hamlet | Loper's Mire | spore-folk | Granny Mildew | none | potions |
| Eelmother | hamlet | The Lantern Fen | tide-born | Netreeve Ottoline Sedge | none | brewing |
| Wick and Reed | town | Loper's Mire | lantern-children | Lampreeve Pim Glimmer | Deep-Watchers, Hearth-Keepers | spellmaking, potions |
| Toadstep | hamlet | The Bone Orchard | quarry-kin | Dame Boulder Plum | none | graft bench |
| Saltmouth | city | The Salt Strand | tide-born | Harbormaster Isolde Brack | Graft-Guild, Deep-Watchers | graft bench, potions, brewing, spellmaking, travel |
| Brinehook | hamlet | The Salt Strand | tide-born | the best harpoon | Graft-Guild | potions, brewing, graft bench, travel |
| Gullcote | hamlet | The Bone Orchard | tide-born | Aldwyn Gull-Tax | none | potions |
| Clay Landing | hamlet | The Salt Strand | kiln-born | Forewoman Terra Glaze | none | graft bench |
| Ribhaven | town | The Bone Orchard | hollow-kin | Orchardman Tobias Spare | Graft-Guild | graft bench, brewing |

| Region | Creatures | Most in a lair | Danger |
|---|---|---|---|
| The Cinder Moor | Rats, skeletons, gulp-hounds | 1 | 1 |
| Heatherback | Gulp-hounds, rats | 3 | 2 |
| The Grey Acres | Skeletons, pale choirists | 2 | 2 |
| The Salt Strand | Chitin-stalkers, sunken thralls | 2 | 2 |
| Loper's Mire | Mire-shoggoths, sunken thralls, lantern-maws | 2 | 3 |
| The Burn | Ocular sentinels, lantern-maws, chitin-stalkers, hollow choirs | 3 | 3 |
| The High Stones, in Heatherback | Rats, gulp-hounds | 1 | 1 |
| The Glass Flats, in the Burn | Chitin-stalkers, ocular sentinels | 2 | 2 |
| The Bone Orchard, in the Salt Strand | Skeletons, sunken thralls | 3 | 2 |
| The Lantern Fen, in Loper's Mire | Lantern-maws, pale choirists | 2 | 2 |

Two things hold everywhere on the moor:

- **Performance:** only creatures near the player update. In `moor_test`'s crowded full-size map, a frame takes about 5 to 9 ms of script time in an optimized build on an M2 Pro, and longest from a couple of tiles up.
- **Flat ground:** see [Limits and Non-Goals](#limits-and-non-goals).

### Baked Dungeons and Shifting Barrows

The crypt generator below is an authoring tool as well as a runtime system.

- **Baked dungeons:** in the standard game, each dungeon is generated once from a chosen seed, written to a map file, and edited by hand. It is then the same for every player, and unique items have fixed locations. All [nine dungeons](#the-nine-dungeons), 19 levels in total, are baked and then reworked by hand. A dungeon's keys fit only its own doors. The other 101, of one to three levels, are baked from the seeds the generator gave them, and each then got something by hand in its last room: a ring of candles, a laid table, a crowd, or something worth the walk.
- **Map files:** `bazel run //ashmoor:bake -- <dungeon> <seed> <depth>` writes one level to `ashmoor/maps/<dungeon>-<depth>.dron`, a `(komodo world)` file, and `-- all` every level that has no map yet. Its `tiles` layer is drawn in characters, and its entities are the spawn, stairs down, anchors, creatures, items, furniture, locks, traps, and secrets. `(ashmoor game_map)` lists the characters and entity kinds, and refuses a map with an unknown one, or with a door, secret, or stairs whose tile and entity disagree.
- **Made in the editor:** a `dungeon` or `building` entity on the moor is both the door and the place behind it, with the ID `dungeon-<entity ID>` or `building-<entity ID>`. Until it is baked it has no map, and its levels are generated from the entity's seed, theme, and danger, or copied from its plan, the same for every player.
- **Shifting Barrows:** a New Game option, chosen on the title screen, that generates every dungeon interior from the run's seed instead. The moor, the entrances, and the quests stay the same. The save stores the choice, and older saves keep their generated barrow.
- **Named anchors:** quests refer to places such as `boss-room` or `shrine`, never to coordinates, so every quest can be finished in either mode.

#### The nine dungeons

Each has a size, a theme, and creatures of its own, and keeps one thing found nowhere else. The treasures other than the Ember Reliquary are `relics` in `(ashmoor weapons)`: Orlo never sells them, and only the standard world has them.

| Dungeon | Door | Levels | What lives there | What to remember it by |
|---|---|---|---|---|
| **Vel Aruun Barrow** | south side of Cinderfell | 3 | every kind of horror, and Aruun | the Ember Reliquary on its pedestal |
| **Skarn Kiln** | the kiln in the northeast | 2 | most kinds of horror, but no sentinels or choir | *Skarn's Ember*, a blade |
| **Anvil Delve** | under Anvil Crag | 2 | chitin-stalkers, rats, and the bones of miners | a mine; its lift lies smashed at the bottom of a cavern, with *The Last Shift*, a mace, inside |
| **Mossback Den** | under Mossback | 1 | gulp-hounds and rats | six hounds asleep around a small bed, and *Runt's Tooth*, a dagger, tucked into it |
| **Nobody's Tollhouse** | in a pillar of Nobody's Gate | 1 | skeletons and pale choirists | a table laid for twenty, with fourteen guests around it, and *Exact Change*, a dagger |
| **The Gullet** | in the skull at the east end of the Ribs | 3 | sunken thralls, shoggoths, and a hollow choir | a swallowed cottage, still furnished, in the second stomach; *The Fishbone*, a spear, at the end |
| **The Fourth Sister** | under a fallen slab by the Three Sisters | 1 | three skeletons | three rooms alike, one skeleton in each, and a fourth with nobody in it but *The Fourth Sister's Staff* |
| **The Marrow Stair** | in the foot of the Broken Finger | 4 | ocular sentinels and skeletons | three levels, each smaller than the last, then a round library of bottles and *Long Marrow*, a bow |
| **The Drowned Lamps** | a pump house far to the southeast | 2 | lantern-maws, thralls, and rats | a flooded hall of pillars, a broken causeway, and *Wick*, a blade, among sixteen candles |

### Modular Tiled Crypts (`(ashmoor crypt)`, `(ashmoor world)`)

An `into-the-crypt`-style modular room assembler makes a dungeon level from a seed. The bake tool uses it, and so do runs with generated dungeons:

- **7×7 authored templates:** 16 handcrafted room templates covering entrances, corridors, pillars, chambers, junctions, vaults, shrines, and the sanctum.
- **Typed connector sockets:** Every cardinal wall face declares a socket (`arch`, `narrow`, `sanctum`, or `none`) plus accepted neighbor room shapes.
- **90° rotations:** Templates rotate cleanly in 90° increments, keeping socket directions and room layouts aligned.
- **BFS expansion & loops:** Starting from the entrance room, rooms snap onto open sockets in breadth-first order. Occasional loop links connect adjacent compatible rooms so crypts twist back on themselves instead of forming sterile trees.
- **Clean boundary sealing & sanctum:** Unconnected boundary exits are sealed with solid stone/moss walls. The deepest room from the entrance becomes the **Grand Reliquary Sanctum**, and flood-fill checks guarantee 100% reachability across every carved floor cell.
- **Determinism:** The same seed always produces the same layout, placements, and boss room, so runs can be shared and replayed in headless tests.

### Buildings (`(ashmoor place)`, `(ashmoor game_map)`)

- **Interiors are places:** each building is a row in the place table, with floors counted from 1, where 1 is the one behind its front door. Each floor is a map file, `ashmoor/maps/<place>-<floor>.dron`, in the same format as a dungeon's. All four of Cinderfell's houses have one, in every kind of run.
- **Passages:** the table pairs the two ends of every door and staircase, so a building can have any number of doors and floors, and leaving always comes out where one went in. Doors onto the street are `house-door` entities in the outdoor world file.
- **Locks:** a front door is never locked, or locked by day (06:00 to 20:00) or by night. It takes the same keys, lockpicking, and *Unlatch* as a dungeon's doors, always opens from inside, and stays unlocked once opened. Orlo locks up by night and Mirella by day; each leaves a spare key with a neighbor.
- **Plans:** a building made in the editor copies the maps of its plan. `cottage`, `longhouse`, `shop`, `tavern`, and `manor` are plans alone, and what lies about in each house made from one is picked by its ID. `guild-hall` is a plan alone, with three floors. The locks between them name a rank in place of hours, and stand open to anyone who holds it in the guild that owns the building.
- **Furniture:** things lie on tables, shelves, and beds. Barrels and chests hold things, and only some are locked.
- **People:** a person's home can be any floor of a building. A `resident` in the world file stands on a building's doorstep there, and in the game lives inside. The building is theirs if its owner is `resident`. The four townsfolk with houses stand outside by day and sleep in their beds.

### Large Outdoor Maps (`(ashmoor world)`, `(ashmoor grid)`, `(ashmoor raycast)`)

- **Size:** maps of 2,560×2,560 tiles are supported. Tiles, wall heights, and automap memory take one byte per tile each and stay in memory, so nothing is streamed.
- **Lookup by area:** creatures, people, and items are kept in 16×16-tile buckets. Each frame looks only at the buckets near the player, so its cost depends on what is near and not on the size of the map.
- **Wall heights:** every wall has a whole number of one-tile stories, 2 outdoors and 1 in dungeons and buildings unless `height-set!` says otherwise. A ray keeps going past a wall to whatever rises above it or, for a viewer higher up, lies behind it: towers and cliffs over ruins, and roofs and cliff tops from above. People, creatures, and items behind a wall are cut off at its top.
- **Standing on things:** outdoors, the player passes over anything no higher than their feet, and lands and stands on walls, roofs, and cliffs. Walking off an edge starts a fall. Walls in dungeons and buildings reach the ceiling, and nobody can leave the map.
- **Ground:** roads, water, marsh, ash, heath, sand, black glass, and lava are walked on like open floor, and have their own colors up close and from afar. Roads, water, and lava have them on the automap too. The floor is drawn as the kind that covers the land around the player, so only patches of other kinds cost extra.
- **The far land:** one picture with a pixel for each 4×4 block of tiles shows roads, water, regions, and settlements as flat colors. `komodo` draws it as a mesh under the rest of the view, so it costs no script time. It is painted when the player first comes to a map.
- **Haze:** outdoors, haze thickens from 5 to 23 tiles away on the ground, and starts 30% farther off for each tile the player is up, which is about 2,200 tiles from 320 up. Over the last 16 of the 64 tiles drawn in detail, walls, creatures, and items fade into the far land, so none of them pop in.
- **Creatures:** only those within 24 tiles of the player update. The rest keep their state, and poison on them waits too. A shot is spent once it is 24 tiles from the player.
- **Automap:** a map too large to fit pans with the player, and `-` and `=` zoom from 55 tiles across out to the whole map. The wider views are pictures with a pixel for each 4×4 or 16×16 block of tiles, repainted only around the player.

### Character Creation & Leveling (`(ashmoor character)`)

- **Attributes (8):** Strength, Intelligence, Willpower, Agility, Speed, Endurance, Personality, Luck. Base values start at 40 (+10 for the class's two favored attributes), adjusted by race and birthsign modifiers.
- **Weird Races (10):** all playable, and all living in Cinderfell. Each has one trait no other has (its gift), one that costs it, a height, and a picture. Names and descriptions are placeholders. The rules are the same for the player and for people, and live in `(ashmoor game_body)` and `resist-damage`.

| Race | Attributes | Height | Gift | Cost |
|---|---|---|---|---|
| **Ashlander** | none | 0.95 | `ash-lungs`: +25% fatigue recovery outside crypts | `stale-breath`: -25% inside them |
| **Tide-Born** | +10 Agility, Willpower; -10 Endurance | 0.9 | `slick-skin`: 20% of blows slide off | `dry-gills`: -30% fatigue recovery outdoors from 6:00 to 18:00 |
| **Hollow-Kin** | +10 Intelligence, Personality; -10 Strength | 1.05 | `spell-absorption`: 25% chance to drink magical or trap damage, as magicka for the player | `hollow-bones`: blows shove and tire half again as much |
| **Spore-Folk** | +10 Endurance, Willpower; -10 Speed | 0.8 | `slow-regen`: half a point of health a second. Also `poison-resistance`: half damage from bile, ichor, and caustic potions | `fire-weakness`: +25% fire damage |
| **Lantern-Child** | +10 Speed, Luck; -10 Personality | 0.7 | `dark-sight`: crypt darkness falls off half as fast, traps are noticed from 3.5 tiles instead of 2.5, and people see as far by night as by day. Also `jump-bonus`, for the player only, since people do not jump | `day-blind`: -15% to hit in sunlight, and people see half as far |
| **Quarry-Kin** | +10 Strength, Endurance; -10 Agility | 1.25 | `rooted`: never shoved or knocked down | `slow-walk`: 85% of walking speed |
| **Thornback** | +10 Endurance, Agility; -10 Personality | 0.75 | `quills`: 2 damage to whoever lands a hand weapon, claw, or tooth on them | `soft-belly`: +20% damage from blows and arrows |
| **Marsh-Loper** | +10 Agility, Speed; -10 Willpower | 1.15 | `long-arms`: +0.4 tiles of melee reach | `cold-blood`: 80% speed from 18:00 to 6:00 |
| **Harkener** | +10 Luck, Intelligence; -10 Strength | 0.85 | `keen-ears`: hears within 9 tiles through walls. The player sees creatures on the automap; people notice the player | `tender-ears`: +25% magical damage |
| **Kiln-Born** | +10 Strength, Willpower; -10 Luck | 1.0 | `hot-hands`: 3 fire damage more with each melee blow | `no-knit`: potions and spells heal half; rest and shrines heal in full |

- **Trade-Off Birthsigns (6):**
  - **The Wanderer** — unremarkable sky, no hidden tether.
  - **The Hungry Star** — 3× max magicka, stunted magicka (no passive regeneration).
  - **The Leap-Frog** — +25 Acrobatics, +5 Speed, absurd jump height; fragile knees on landing.
  - **The Sunken Bell** — +15 Endurance and `spell-resistance` (−40% magical and trap damage); lead-footed (−10 Speed).
  - **The Whisperer** — +15 Personality, +15 Illusion, +15 Mercantile; soft hands (−10 Blunt, −10 Armor).
  - **The Cinder-Moth** — +10 Speed, +15 Destruction, fast attacks and `fire-power` (+25% fire spell damage); −10 Endurance, −10 starting HP, and a bright aura that betrays stealth.
- **Skills (18 across 3 specializations):**
  - *Combat:* Blade, Armor, Athletics, Blunt, Spear, Block.
  - *Magic:* Destruction, Restoration, Alteration, Illusion, Mysticism, Alchemy, Grafting.
  - *Stealth:* Short-Blade, Marksman, Acrobatics, Mercantile, Sneak.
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

### Jumping (`(ashmoor game)`)

- **Height:** `0.2 + 0.008 × Acrobatics + 0.002 × Strength` tiles, lowered by the same load that slows walking, ×1.5 with `jump-bonus` and ×2 with `high-jump`. *Icarian Vault* adds 0.9 tiles per 100 magnitude, whether cast before or during the jump.
- **Air control:** The player keeps their takeoff velocity, so a sprinting jump goes farther, and sprinting costs nothing in the air; input nudges it by 1.5 tiles/s². Barrow ceilings stop the rise at 0.4 tiles.
- **Cost & practice:** 8 fatigue and a little Acrobatics practice per jump.
- **Falls:** Each tile fallen past `1.5 + 0.025 × Acrobatics` costs 12 health. `fragile-landing` costs 3 more on every landing.

### Leaping (`(ashmoor game)`)

Holding `Space` outdoors for more than 0.2 s charges a leap. Letting go launches it at 45 degrees, the way the player faces; where they look up or down does not matter. Under a roof `Space` only jumps.

| Acrobatics | Full charge | Farthest leap |
|---|---|---|
| 0 | 0.25 s | 4 tiles |
| 25 | 0.5 s | 6 tiles |
| 50 | 3 s | 40 tiles |
| 75 | 8 s | 250 tiles |
| 100 | 20 s | 1,280 tiles |

- **Between rows** (`leap-table`) both columns grow by the same factor for each point. Distance is proportional to charge, so letting go early gives a shorter leap. Race, birthsign, and load change neither column.
- **Fortify Jump** adds four tiles for each tile that it lifts the player, whatever the charge.
- **Cost & practice:** 8 fatigue plus 0.1 a tile. A player without enough of it leaps only as far as it lasts, and the meter says so. Practice is a quarter of the fatigue spent, the same rate as a jump.
- **Steering** nudges a leap by 0.5 tiles/s², which moves the landing by up to about a sixth of its length.
- **Landing** stops the player where they come down. The height that skill took them to is safe; height from Fortify Jump, or from starting on something tall, counts as a fall. On the way up, a wall only holds the player back until they clear its top.
- **Passing over** a place neither names it nor puts it on the automap.

### Directional & Charged Combat (`(ashmoor combat)`)

Melee follows Morrowind: the player's skill decides whether a blow lands. Animation and feedback make each swing feel physical, whatever the roll.

- **Swing phases:** a released swing connects partway through its animation, and the target is chosen at that moment. Phase lengths scale with weapon speed. One attack pressed during recovery is remembered.
- **Visible misses:** trained fighters can still miss. The target visibly dodges, with its own callout and sound. Each class starts with a weapon it is trained in.
- **Weight:** landed hits push creatures back by damage and weapon weight and pause them briefly. Anyone knocked to zero fatigue falls down, the player included. Creatures keep apart, circle between attacks, and some flee when badly hurt.
- **Movement-driven strikes (`strike-kind`):** Strafe for a **slash**, step forward or back for a **thrust**, or stand/pivot for a **chop**. Each weapon defines separate `chop`, `slash`, and `thrust` damage ranges (e.g., spears favor thrusts, maces favor chops, mandibles tear on slashes).
- **Bows, like Skyrim's:** holding attack draws the bow, for as long as the player likes, and releasing looses the arrow. Blocking lowers it instead. An early release gives a slower, weaker arrow (6–18 tiles/s). Marksman raises damage (`bow-damage`) and draw speed (`draw-rate`); heavier bows hit harder and draw slower. Drawing slows walking, and holding a full draw costs fatigue.
- **Arrow flight:** arrows leave the eye toward the crosshair, up and down included, and drop with distance, so far shots need aiming high. They pass over low targets and stay where they land. Any arrow that touches its target hits, with no roll, then staggers and applies living traits like a melee strike. Spells still fly level and strike whatever stands in their way.
- **Arrows are things (`arrow-catalog` in `(ashmoor items)`):** each shot spends one, and a bow with none does not draw. A kind's damage is added to the bow's before the draw and Marksman scale both, and its traits work beside the bow's, each trait once. A miss becomes a loose item. Of those that hit, 60% stay whole in the target, to be taken when its corpse is harvested, and the rest break. Only an arrow shot over the edge of the map is lost. Orlo sells bundles of ten and buys singles; each barrow level has one bunch lying about. Starting with a bow, or loading a save from before arrows ran out that has one, gives 20 iron arrows.
- **Unseen shots:** an arrow does double damage if the player was sneaking and nobody, person or creature, had noticed them when it was loosed. That is when the HUD says *hidden*.
- **Hold-to-charge windup:** Charging interpolates between the minimum and maximum of the chosen directional range (`weapon-damage`), scales fatigue spent (`charge-fatigue`), and combines with Strength and a small jitter roll. Bows use the thrust range, scaled down further by a short draw.
- **Skill classes & odds:** Hit chance (`weapon-hit-chance`) rolls against the equipped melee weapon's governing skill (`blade`, `short-blade`, `blunt`, or `spear`), Agility, Luck, fatigue fraction, and living weapon traits like `true-sight` (+8%). Armor absorbs damage as d² / (d + rating).
- **Block & Stagger:** `block-chance` deflects incoming blows using Block (falling back to Armor where needed), Agility, Luck, shield bonus, and fatigue. Heavy hits dealing at least 25% of a target's max HP trigger **Stagger** (`stagger-hit?`), interrupting enemy windup telegraphs.

### Sprinting (`(ashmoor game)`)

Holding `Shift` while moving forward runs at 1.6× walking speed. It costs 28 fatigue a second, less 0.1 per point of Athletics (`sprint-fatigue`), which always outruns recovery. When fatigue runs out the sprint ends, and `Shift` must be pressed again to start another. Carrying more than capacity, raising a guard, charging a weapon, or drawing a bow prevents or ends a sprint. A tile sprinted teaches Athletics twice as much as a tile walked, but sprinting footfalls wake creatures within 10 tiles, through walls and *Whisper-Veil* alike; walking wakes only those that see you within 8.

### Sneaking (`(ashmoor game_body)`)

`Z` sneaks or stands up again. Sneaking halves walking speed, rules out sprinting, and makes no footstep sounds. It shortens the distance at which creatures (8 tiles) and people (see **Sight**) notice the player by 25%, and by a further 0.6% for each point of Sneak (`stealth-range`). *The Cinder-Moth*'s bright aura makes that distance a quarter longer. *Whisper-Veil* hides the player from people too, by whichever of the two hides them better. The HUD says whether anyone has noticed. Each tile crept past someone who would have noticed the player walking teaches Sneak in place of Athletics.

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

### Wear, Enchanting & Books (`(ashmoor gear)`, `(ashmoor game_gear)`, `(ashmoor books)`)

- **Wear:** a weapon lasts 200 hits and a piece of armor 100. Gear works as new until it is half worn, then falls off evenly to half its damage or rating once broken. It never disappears. A broken thing is worth half, and repair costs what the wear took off its value, so mending things to sell never profits.
- **Souls:** a creature the player kills leaves its soul in an empty soul jar they carry, or in place of the weakest soul weaker than its own. Its strength is the creature's full health.
- **Enchanting:** a soul gives a magnitude of 2 + health/12, up to 12, and 10 + health charges, up to 120. The effect of a thing can never be changed; another soul recharges it up to its first charge. Weapons take `ember`, `rot`, or `thirst`, and armor `mending`, `cinders`, or `breath`. Each blow landed or taken spends a charge.
- **Books:** a book is a misc item whose ID finds its text and, for five of the eight, the skill it raises by a point on the first reading.
- **Saves:** weapon and armor records have the optional keys `wear` and `enchant`, a filled soul jar keeps its soul as `charges`, and the optional character key `read` lists the books read.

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

The village beneath the volcano expands beyond a single shrine-keeper into a small cast of eccentrics and eight joinable factions. Names and quest plots are placeholders until the story is settled.

- **Ilsa Marrow** — hedge-priest tending the Hearth Shrine and the Ember Reliquary quest.
- **Orlo** — the grafting smith who bolts harvested creature organs onto your hilts, tangs, and pommels (and gossips fondly about teeth).
- **Mirella** — the odd-broker dealing in curios, potions, gear, and Mercantile bargains.
- **Barnaby** — the stargazer cataloging birthsigns, bad omens, and custom spellcraft notes.
- **Factions:**
  - **Hearth-Keepers** — shrine wardens protecting the living coal and keeping the dead quiet.
  - **Graft-Guild** — barrow-barbers and organ-forgers pushing weapon anatomy past polite limits.
  - **Deep-Watchers** — watchers of the sunken bell, eyes, and creeping choir beneath the moor.
  - **Iron Oath** — sworn fighters who hold roads, gates, and grudges.
  - **Glass College** — mages who grind lenses, look too closely, and publish.
  - **Quiet Hands** — thieves, who buy what honest shops refuse and know which clerk keeps the bounties.
  - **Salt Company** — traders in salt, tallow, and insurance.
  - **Last Courtesy** — killers for hire, with excellent manners.

Everyone in Cinderfell is a row in the `(ashmoor people)` table: ID, name, species, guild and rank, home and facing, services, lessons, level, disposition, response to an attack, what they carry, and, for a guard, their duty. Their species decides their size, traits, and picture. Adding a person takes a row and nothing else. People of other settlements are `townsfolk` or, indoors, `resident`s in the world file, with a name, species, guild, level, and at most one service and one lesson. Guards everywhere are `guard`s there. Someone with no lines of their own uses shared ones (below), sells what their services name, and speaks for their guild.

- **Bodies:** each person has a creature's body, with health and fighting skill set by level, so weapons, arrows, spells, staggers, and falls work on people too. They ignore the player until attacked. Then their liking (below) drops by 30, they stop talking, and they fight back or run, until the player is out of sight.
- **Facing:** a person faces the way their row says, turns to whoever talks to them, and is drawn from behind when seen from there.
- **Sight:** a person makes out the player from 14 tiles in daylight and 5 in the dark (`game-notice-range`). `dark-sight` keeps the 14 at night, `day-blind` halves it by day, and `keen-ears` hears from 9 whatever the light. An angry person who can no longer make out the player gives up. Eyewitnesses (below) see as far.
- **Death:** the dead stay dead and offer nothing. `E` searches the body once for what they carried. Killing someone an unfinished quest needs, the reliquary's giver or the last of a guild with quests left, shows a warning, and the game goes on. A faction quest can be reported to any living member of the guild.

**Guild halls and rank (`(ashmoor factions)`, `(ashmoor game_guild)`).** Each guild has halls in Cinderfell and several other settlements, with a head of rank 4, a storekeeper of rank 2, and a newcomer of rank 1. Those of Cinderfell, Hushwick, and Brinehook are `hall-staff` in `(ashmoor people)`, and there only while the world file has the building. The others are residents.

| Rank | Opens |
|---|---|
| 1 | The members' floor and its supply chests, which fill again after 72 hours; mending potions from the stores |
| 2 | A bed, which also cures trap statuses and side effects and strengthens for a while; iron arrows |
| 3 | A chest of one's own, the same in every hall of the guild; a weapon made for members |
| 4 | The inner room and its supplies; black-glass arrows |
| 5 | The guild's best weapon |

- **Discount:** each rank takes 4% off what the guild's people ask for goods and lessons, never below what a thing is worth, so buying and selling back never profits.
- **Duties:** a row of `duties` names who gives it, from which rank, what it asks (slay, bring, visit, deliver, steal, or kill), and what it pays. It can be taken again 72 hours after the report, which any living member of the guild will hear.
- **Quests:** each guild has at least eight, given in two settlements, and they earn enough reputation for every rank. Some end in a choice at a shrine (below). The rest are *errands*, which are duties asked only once. Both kinds of rows, `duty-rows` and `errand-rows`, are in `(ashmoor guild_work)`. If whoever gives or receives an errand is dead, another member stands in, and a mark who is already dead counts as done. Creatures on the moor never come back, so `guild_quests_test` checks that there are at least twice as many as all the guilds ask for.
- **Rivals (`rivalries`):** each guild has one. Two pairs are sworn enemies: the Iron Oath and the Last Courtesy, and the Quiet Hands and the Salt Company. Reaching rank 3 in one shuts the player out of the other for good, with its quests closed, so no character can finish both. The menu warns before that promotion. The other two pairs, the Hearth-Keepers and the Graft-Guild, and the Deep-Watchers and the Glass College, are only cool. While the player holds rank 3 or more in one and stands higher there, the other's doors and stores treat them as rank 1. Both can still be finished.
- **The Quiet Hands' storekeepers** have the `fence` service. They buy stolen goods from members and sell nothing at that counter. For half of what is owed, they also make a bounty in any settlement go missing.
- **Standing:** a crime against the guild or a member that is noticed suspends the player, and a second expels them. Trespass alone never expels. Out of good standing the rank is kept in name and counts for nothing: no services, duties, quests, promotions, or open doors. A member of rank 3 or higher takes amends, 50 marks per rank for a suspension and 150 for an expulsion, at most twice per guild. What is in one's own chest can always be taken back out.

**Ownership and theft (`(ashmoor game_theft)`).** A person or a guild can own a building, with everything loose in it and all its chests and barrels (the owner in the `(ashmoor place)` table), or a loose thing in the open (its `:owner` in the world file, or `none`). What the dead owned is anyone's. The prompt says **Steal** where it would say Take or Open.

- **Witnesses:** anyone within their own range of sight, with nothing in the way, sees a theft. They also hear what goes on behind their backs, unless the player sneaks and their ears are not keen. When anyone sees, the owner's liking drops by 20, or the guild's reputation does, which every member feels by half. Only being seen adds to a bounty.
- **Stolen things** stay marked with their owner while carried, dropped, taken again, and saved. Orlo turns them down, before any haggling, and the Quiet Hands do not. In a stack the honest ones are sold and used up first, and the stolen ones dropped first. Marks (money) cannot be told apart, and what is brewed or grafted from stolen organs is clean, as is a stolen arrow once shot.
- **Pockets:** while sneaking, `E` picks the pocket of a calm person in place of talking. Someone who notices the player always catches them. Otherwise the chance is 40%, plus Sneak and a quarter of Agility, less 3 for each of their levels, from 5% to 95% (`pick-chance`). Success takes all they carry, which is then not on their corpse; getting caught costs 20 of their liking, gains nothing, and counts as a theft they saw. Others nearby can witness it.

**Crime and bounties (`(ashmoor game_law)`, `(ashmoor game_theft)`).** A crime that nobody sees costs nothing, whatever it is.

| Crime | Fine | When |
|---|---|---|
| Trespass | 10 | forcing the locked door of someone's house by any means, or being in it during the hours its door is locked; once in 12 hours for each house |
| Theft | 25 | taking what someone owns, or a hand caught in a pocket |
| Assault | 40 | the first blow or harmful spell that anyone sees, hit or miss; once for as long as the victim stays angry |
| Murder | 1000 | the killing blow, in place of an assault |

- **Eyewitnesses:** a living person, the victim included, who at that moment faces the player with nothing in the way, near enough to tell who it is. For violence they must see the victim in the same way. Walls and closed doors block sight. Hearing does not count, so someone who hears a theft behind them likes the player less, and that is all. The distance (`witness-range`) is that of **Sight** without keen ears, so darkness shortens it, and sneaking and *Whisper-Veil* shorten it further. *The Cinder-Moth*'s bright aura makes it a quarter longer. The screen names one witness, the fine, and the new total.
- **Settlements:** each keeps its own bounty, listed on the character sheet. The settlement nearest to a crime keeps the law there, and a house or dungeon goes by its door. People speak of what is owed where they live.
- **Guards (`(ashmoor game_guard)`):** a `guard` in the world file is a person who walks the settlement they live in, straight on until something is in the way, then to one side. One who sees a player with a bounty there, by the same rule as a witness, comes to arrest them, and gives up when they lose sight of them. They do not follow through doors.
- **Arrest:** the player pays, serves time, or resists. Serving takes a day for each 100 marks or part of it, and each day takes a point off a random skill, never below 5. All stolen goods carried are taken. A guard who is resisted attacks, and so does any other who sees the fight. The bounty stands.

Dialogue stays keyword-topic based with Personality/reputation-gated lines, and quest stages append dated entries to the journal. A conversation is a scrolling transcript. Hearing a keyword teaches its topic, which is saved and then offered by everyone who knows it; services and quest actions are always listed.

**Shared lines (`(ashmoor lines)`).** Anyone can be asked their name, their trade, their settlement, nearby places, who rules there, the other peoples, who lives where, and the latest rumor, without having heard of them first. Other topics are offered by whoever has a line on them. A line is a row of a topic, conditions, and text:

| Condition | The speaker |
|---|---|
| `person` | is this one |
| `species`, `guild` | belongs to it |
| `rank` | holds at least this rank in their guild |
| `settlement`, `region` | has their home there |
| `disposition` | likes the player between these two values |
| `player` | is speaking to a player of this species |
| `attitude` | sees the player's species between these two values, whatever the player has done |
| `bounty` | lives where the player owes at least this much |
| `duty` | has this duty, which can only be `guard` |
| `abroad` | lives outside every settlement |
| `standing` | is in a guild where the player is an `outsider`, `suspended`, `expelled`, or a sworn `rival`, or of a rank `below`, `level` with, or `above` theirs |

The line with the most conditions wins, and one for a person beats any shared one. When counts tie, conditions rank in this order: duty, abroad, or standing, bounty, disposition, player, attitude, settlement, rank, guild, species, region. Text can fill in the speaker's name, rank, settlement, and region, the player's species where a condition is about it, the name of any place in `(ashmoor place)`, and directions worked out from the speaker's home to the three nearest dungeon doors there. A line naming an unknown place, species, or guild stops the game at startup. Every topic everyone can be asked needs one line with no conditions.

**Species attitudes (`(ashmoor attitudes)`).** What the species make of one another is in [`maps/species.dron`](maps/species.dron), checked at startup. The grudges and history there are placeholders until the story is settled, and changing them takes no code.

| Section | Holds |
|---|---|
| `:toward` | Every species' attitude toward every other, from -50 to 50. Nobody minds their own |
| `:regions` | Attitudes that differ among those who live in a region |
| `:people` | Attitudes of one person that differ from their people's, for better or worse |
| `:refuses-at` | How badly someone must see the player before they refuse to trade or teach |
| `:guilds` | The disposition a guild's member needs before swearing in each species |
| `:quarters` | The parts of a settlement, by area in tiles from its middle, and who lives in each. The HUD names the one the player is in |
| `:history` | Past events, which become topics once somebody names them |
| `:lines` | Rows for shared lines: asides, refusals, opinions, mutterings, and each species' own account of each event |

- **Standing:** what a species makes of the player's deeds, from -100 to 100, wherever its people live. Attacking someone costs 5 with their species and killing them 15 more. Finishing a guild quest earns 10 with the species of whoever hears the report, and the reliquary's return earns 15. The character sheet lists it, and saves keep it as the optional character key `standings`.
- **Refusals:** someone refuses when their attitude, half their species' standing, and any liking above zero add up to `:refuses-at` or less. So deeds win over a people, and charm wins over one person. Quests and talk are never refused.
- **Muttering:** every 20 seconds or so, someone calm within 4 tiles says aloud what they think of the neighbors, once each.
- **Nothing essential is locked:** every species can finish the main quest, join at least half the guilds, and buy potions and arrows somewhere, before winning anyone over. `attitudes_test` plays each species through every settlement to prove it.

**Persuasion, haggling, and trainers (`(ashmoor game_social)`).** A person's disposition is their faction's view of the player (Mirella has none), Personality, how far their row's disposition is from 50, their attitude to the player's species, half the player's standing with theirs, and a personal *liking* from -100 to 100 that starts at zero. Saves keep liking as the optional character key `dispositions`.

| Approach | Chance to work | Works | Fails |
|---|---|---|---|
| Admire | 30 + Personality/2 + Mercantile/2 - liking | +5 | -5 |
| Taunt | the same, ignoring liking | -10 | 0 |
| Bribe 10 / 100 marks | Admire's, +10 / +40 | +8 / +25, and the marks are spent | -5, and the marks are kept |

- **Haggling:** the chance to take an offer is Mercantile + disposition - 4 for each percent it strays from the asking price. Nobody sells for less than an item's base value or pays more than it, so buying and reselling never profits. A refusal costs 3 liking. Weapons, armor, and sales at a graft bench and anyone's potions can be haggled over; spells have fixed prices.
- **Trainers:** a lesson raises a skill by one and takes two hours. Its base value is four marks per current level, priced like any other purchase.

| Trainer | Teaches, up to level |
|---|---|
| Ilsa | Restoration 50, Block 40, Blade 35 |
| Orlo | Grafting 60, Short Blade 45, Blunt 40 |
| Mirella | Mercantile 60, Alchemy 55, Illusion 40 |
| Barnaby | Mysticism 60, Alteration 50, Destruction 45 |

**Daily routines (`(ashmoor game_routine)`).** Where someone should be follows from the hour alone, so saves hold nothing about it. A day has three parts, each shifted by up to half an hour from one person to the next:

| Task | Hours | Where |
|---|---|---|
| Sleep | about 22:00 to 5:15 | their `bed` in the people table, or their home |
| Work | until 20:00 with services or lessons to offer, otherwise about 14:00 | their home |
| Roam | the rest | tiles up to 4 away in plain view of home, another each half hour |

- **Getting there:** people the player can see walk by the shortest way, through doors. The rest are simply there, as everyone is after a rest or a load.
- **Exceptions:** guards patrol instead. Hostile people drop their routine, and rows with `stays` have none.
- **Asleep:** a sleeper notices nothing, witnesses nothing, and says nothing until woken by talk or an attack.
- **Closed:** services, lessons, guild stores, and paid travel are shut from 20:00 to 6:00, whoever offers them.

The Hearth Shrine in the square grants **Hearth's Warmth** once every 12 in-game hours: it clears trap statuses and alchemy side effects, refills health and fatigue (and magicka, unless `stunted-magicka`), and raises a ward of +5 armor for 90 seconds, or +12 for 240 seconds once the Ember Reliquary is back. Saves keep the hour of the last blessing as the optional character key `blessed-at`. Windows glow from dusk to dawn, and townsfolk who stand still sway in the picture only.

Each of the fourteen faction quests that end in a choice has a shrine. Six are in Vel Aruun Barrow: *The Cold Brazier* and *The Gilded Maw* at depth 1, *The Unquiet Bell* and *The Salt Lantern* at depth 2, *The Living Hilt* and *The Drowned Choir* at depth 3. Three are at depth 2 of dungeons across the moor: *The Unlit Lamp* in The Drowned Lamps, *The Cooling Heart* in Anvil Delve, and *The Long Swallow* in The Gullet. The last quest of each newer guild is in one more: *The Unpaid Toll* in Nobody's Tollhouse, *The Unfinished Equation* in Skarn Kiln, *The Fifth Place* in The Fourth Sister, *The Green Ledger* in Mossback Den, and *The Guest Below* at the bottom of The Marrow Stair. A quest names its level and an anchor on it (`shrine-1` or `shrine-2`), never coordinates; every dungeon level also anchors its `boss-room`. The anchor's cell comes from the level's map, or from the seed when dungeons are generated; it glows in the world, and never shows on the automap, from acceptance until the player burns, spares, or harvests what is there. The choice is final and moves the quest to stage 20; reporting to a member of the faction pays the reward and moves it to stage 30. Saves store an unreported choice as quest code 21–23 (burn, spare, harvest), and a finished quest as 31–33.

### Persistent Atomic Saves (`(ashmoor save)`)

Saves live at `$HOME/.ashmoor-save.scm` (or `#f` if `$HOME` is unset) as a versioned, strictly validated s-expression envelope (`save-version` = 7):

```scheme
(ashmoor-save
  (version 7)
  (seed <nonneg-int>)
  (location (<place-id> . <depth>))
  (x <nonneg-real>) (y <nonneg-real>) (angle <finite-real>) (hours <nonneg-real>)
  (character <race/birthsign/class/level/attributes/skills/increases/vitals/gold/custom spells/factions>)
  (inventory <items>)
  (organs <organ-id . count alist>)
  (weapons <grafted and standard weapon records>)
  (mark <#f or (location x y angle) alist>)
  (quest-stage <nonneg-int>)
  (journal <(hours . text) entries>)
  (kills <nonneg-int>) (potions <nonneg-int>) (reliquary? <boolean>)
  (crypts <(location . delta) alist, towns included>)
  (people <(id location x y angle health hostile? emptied?) rows>)
  (shifting? <boolean>))
```

- **Locations:** a location pairs an ID from the `(ashmoor place)` table with a depth: 0 in the open, 1 and up in a dungeon or a building, as in `(cinderfell . 0)`, `(vel-aruun . 2)`, and `(orlo-house . 1)`. Positions are measured within that level. A save naming an unknown place or depth is refused, except for a dungeon or building made in the editor and since removed: its changes are forgotten, and anyone inside is back at the start.
- **Generated or baked:** `shifting?` is true when the run's dungeons are generated from its seed, and false when they are loaded from their maps.
- **Level deltas:** towns, crypts, and interiors are built afresh or loaded again, so each built level saves only what changed: `slain` creatures (index, or outdoors the entity ID; corpse position; harvested), `opened` locks, `traps` (detected, disarmed, triggered), revealed `secrets`, the `items` lying there, and the `explored` automap as run lengths. Living creatures return to their posts at full health. The optional character keys `found` and `gathered` hold the entity IDs of places found, and of gathered plants with the hour of each.
- **Loose items:** an item row is `(kind x y amount)` on the floor, or `(kind x y amount z thing)`, where `z` is the height it lies at and `thing` is the weapon, armor, potion, organ, or misc item as the inventory saves it. One that belongs to someone has their ID, or their guild's, after that. Furniture is part of the level and is not saved. Arrows in a corpse are listed by ID at the end of its `slain` row; those in a living creature or in the air are saved as lying below it.
- **People:** everyone is saved by ID. Anyone a save does not mention is as the table has them, and an ID no longer in the table is skipped. Arrows in a person are listed by ID at the end of their row.
- **Exact potions and growth:** brewed potions save their full recipe results, and characters save the skill increases that drive level-up multipliers.
- **Stolen things:** the optional character key `stolen` lists each one carried as `(kind thing owner)`. In a save from before theft nothing is stolen, and loose things in houses already visited belong to nobody.
- **Guilds:** `factions` holds a number for each rank, reputation, and quest. `<guild>-standing` is added once there has been trouble (ten times the amends made, plus 1 if suspended or 2 if expelled), and `duty-<id>` once a duty is taken (progress plus 1, or 1000 plus the hour of the last report). The optional character key `supplies` lists what was opened in guild halls and when, and `chests` the items in the player's own.
- **Bounties:** the optional character key `bounties` lists `(settlement . marks)`, with the settlement's entity ID in the world file. A save without it owes nothing.
- **Version 1 to 6 files:** these still load and are written back as version 7. The outdoors was only the region around Cinderfell in version 6, and only the town before that, so everything outdoors moves to where that part now is: the player, the Mark, people, items, the slain, and the explored map.
- **Version 1 to 4 files:** they get `shifting?` true, so they keep the barrow their seed made.
- **Version 1 to 3 files:** everyone is alive and at home.
- **Version 1 and 2 files:** their one barrow becomes Vel Aruun, and town positions and Marks stay in Cinderfell.
- **Version 1 files:** their crypts are generated afresh, their potions are recomputed at the character's current alchemy skill, and their increases are estimated from skills gained since creation.

- **Safe write staging:** `summa`'s R7RS `(scheme file)` provides `file-exists?`, `delete-file`, and `call-with-{input,output}-file` (without `rename-file`). `write-save-file!` validates and serializes the payload in memory, writes it to `<path>.tmp`, reads `<path>.tmp` back to verify integrity, replaces `<path>` only after verification succeeds, and cleans up `<path>.tmp`.
- **Fail-safe reads:** `read-save-file` and `sexp->save` catch errors and reject missing, empty, truncated, trailing-garbage, wrong-version, duplicate/missing/unknown-key, or out-of-range files by returning `#f` without crashing.

---

## Controls

| Key / Input | Action |
|---|---|
| `W` `S` / `↑` `↓` | Walk forward / back (also picks **thrust**) |
| `A` `D` | Strafe (also picks **slash**) |
| Mouse / `←` `→` | Look (once mouse is captured) / turn |
| `Space` | Jump when tapped; outdoors, hold to charge a leap |
| Left click | Capture mouse; tap or hold-to-charge directional strike (`chop` / `slash` / `thrust`); hold to draw a bow, release to loose |
| Left click *(in menus)* | Choose rows, tabs, arrows, and buttons, or a colored keyword in a reply |
| Hover / double-click / drag *(in inventory)* | Compare an item with what is worn / equip, unequip, or drink it / move it onto or off the paper doll |
| Scroll wheel / `[` `]` | Previous / next spell; in menus the wheel scrolls long lists |
| Right click / `B` | Raise shield / Block; lowers a drawn bow |
| `F` / `H` *(+ quick-slots)* | Cast spells (*Cinder Dart* / *Mend Flesh* and expanded spellbook) |
| `E` | Talk (or pick a pocket, while sneaking), take or steal, open, harvest fallen creatures, or search the dead |
| `X` / `R` *(in inventory)* | Drop one of the selected item / the whole stack |
| `T` | Ready the next kind of arrow |
| `Q` | Drink a potion of mending |
| `R` | Rest (8 hours; restores stats and triggers level-up if ready) |
| `J` / `C` / `M` | Journal / character sheet / automap |
| `-` / `=` | Zoom the open automap out / in, on maps too large to fit |
| `O` / `L` | Quick-save / quick-load via `(ashmoor save)` |
| `Shift` | Hold while moving forward to sprint |
| `Z` | Sneak, or stand up again |
| `Esc` | Release mouse; when free, open pause menu |

Opening a menu or conversation releases the mouse automatically, and closing it resumes mouse look. After `Esc` releases the mouse, click inside the view to recapture look.

---

## Architecture

| Library | Responsibility |
|---|---|
| `(ashmoor rng)` | Seeded PRNG driving deterministic gameplay and dungeon generation |
| `(ashmoor crypt)` | Modular 7×7 room templates, typed N/E/S/W sockets, 90° rotations, BFS assembly, loops, sealing, and sanctum placement |
| `(ashmoor world)` | Tile maps, wall heights, Cinderfell ASCII layout, `generate-dungeon` wrapper over `(ashmoor crypt)`, flood fill, and automap memory |
| `(ashmoor grid)` | Creatures and items sorted into areas of the map, to find those near a spot |
| `(ashmoor place)` | Table of exteriors, towns, dungeons, and interiors by ID, with their entrances, passages, and depth counts |
| `(ashmoor danger)` | Regions with how dangerous each is, and which regions and dungeons people and signs warn about |
| `(ashmoor raycast)` | DDA ray casting (every visible wall and roof along a ray, with its distance, face, texture coordinate, and height) and line of sight |
| `(ashmoor lighting)` | Perspective floor bands, deterministic wall sconce placement, and light pools that walls block |
| `(ashmoor character)` | 10 races, 6 birthsigns, 18 skills, 6 preset classes, custom class builder, use-based progress, and leveling |
| `(ashmoor game_body)` | What species traits do to the player and to people: breath, pace, sight, hearing, reach |
| `(ashmoor magic)` | 13 spell effects, 12 whimsical Morrowind-style spells, cast odds, and custom spellmaking |
| `(ashmoor weapons)` | Organ parts, living traits, directional weapon profiles, `graft-weapon`, catalog, and modular 16×24 ASCII weapon sprites |
| `(ashmoor gear)` | How weapons and armor wear, what mending costs, and enchantments and their charges |
| `(ashmoor books)` | The books, their text, and what they teach |
| `(ashmoor combat)` | Directional `chop`/`slash`/`thrust`, charge scaling, hit/damage/armor rolls, Block, and Stagger |
| `(ashmoor creature)` | Legacy + Lovecraftian bestiary, windup telegraphs, stagger timers, organ harvest tables, and wall-sliding AI |
| `(ashmoor items)` | Name, weight, and value of anything that can be carried or lie loose, the clutter and arrow catalogs, and furniture heights |
| `(ashmoor item_art)` | Pixel art for loose items and furniture |
| `(ashmoor creature_art)` | Walk, attack, hurt, and corpse pixel art for every creature |
| `(ashmoor people)` | Table of people by ID, the services they can offer, and their bodies, and facing in a running game |
| `(ashmoor guild_work)` | What each guild asks: duties that come round again, and errands asked once |
| `(ashmoor attitudes)` | How the species see one another, guild terms, quarters, and history, from `maps/species.dron` |
| `(ashmoor lines)` | Dialogue lines shared by species, guild, and place, and which one a person uses |
| `(ashmoor dialogue)` | Keyword topics, quest stages, journal entries, and word wrapping |
| `(ashmoor save)` | Versioned s-expression save schema, strict validation, and staged `$HOME/.ashmoor-save.scm` I/O |
| `(ashmoor game_crypt)` | Crypt level record, tier creature and loot scaling, and seeded lock, trap, secret, and anchor placement |
| `(ashmoor game_map)` | Dungeon levels as `(komodo world)` files, and where a run's levels come from |
| `(ashmoor bake)` | The bake command |
| `(ashmoor moor_editor)` | What the world editor can paint and place on the moor, its check, and saving |
| `(ashmoor map_editor)` | The same for dungeons and buildings: fitting doors, baking, their maps, and saving all of it |
| `(ashmoor generate)` | The generate command: land, roads, stops, lairs, settlements, and the ways into dungeons from a seed and `maps/regions.dron`, laid around what people made |
| `(ashmoor game_state)` | Mutable session record, its accessors, and helpers shared by the `game` libraries |
| `(ashmoor game_trade)` | Prices, shops, inventory, organ alchemy, spellmaking, grafting, and their menu keys |
| `(ashmoor game_gear)` | Wear in a running game, repair, catching souls, enchanting, and their menu keys |
| `(ashmoor game_routine)` | Where people are at each hour, and how they walk there |
| `(ashmoor game_law)` | What each crime costs, and the bounty in each settlement |
| `(ashmoor game_theft)` | Who notices the player, who owns what, crimes and their eyewitnesses, and picking pockets |
| `(ashmoor game_guild)` | Guild halls and what rank opens in them, stores, duties and errands, cleared bounties, and the player's own chest |
| `(ashmoor game_guard)` | Guards' patrols, pursuit, and arrest |
| `(ashmoor game_save)` | Encodes and restores sessions as `(ashmoor save)` data |
| `(ashmoor game)` | Session state machine tying all headless rules together, and the one public interface to the `game_*` libraries |
| `(ashmoor menu)` | Menu layout shared by rendering and mouse hit-testing |

`main.scm` handles input and rendering only: textured wall slices, perspective floor bands, sconce light pools, distance fog, depth-tested billboard sprites, first-person weapon rendering, HUD, and menus. Everything under `lib/ashmoor/` runs headless and is covered by tests under `ashmoor/tests/`.

---

## Roadmap

Epic #56 built the systems described above: modular crypts, directional combat, the bestiary, organ-forged weapons, character builds, spellmaking, alchemy, factions, saves, audio, and the responsive layout. Epic #151 turned them into an open, Morrowind-like moor.

1. **Mouse and conversation (complete):** Mouse support in every menu (#152, #153), scrolling conversations (#154), and the paper doll inventory (#155).
2. **Combat feel (complete):** Swing phases (#156), movement weight (#157), trained starting weapons and visible dodges (#158), knockback and knockdowns (#159), and creature frames (#160).
3. **Movement and bows (complete):** Jump (#199), sprint (#200), Skyrim-style bows (#201), and arrows as items (#202).
4. **Places and dungeons (complete):** Place IDs (#161), the baked Vel Aruun (#165), Shifting Barrows (#166), and nine dungeons made with the most care (#167).
5. **World files and editor (complete):** The console in every game (#242), the outdoor world file (#243), editing the moor in place (#244), and editing its dungeons (#245).
6. **The open moor (complete):** Large outdoor maps (#162), support for the full-size map (#203), the first region with two dungeons (#163), the full-size map's generator (#204), reasons to wander (#188), the first pass over all six regions with three settlements (#164), and the full set of settlements and dungeons (#205).
7. **People, buildings, and crime (complete):** Townsfolk as people (#190), species (#191) and their attitudes (#193), shared dialogue (#192), guild halls and rank (#197), more guilds (#198), interiors (#194), loose items (#195), theft (#170), and bounties (#196).
8. **Morrowind systems (complete):** Spoken directions and paid travel (#168), danger by region and fixed unique loot (#169), persuasion and trainers (#171), and books, enchanting, wear, and routines (#172).
9. **Leaping across the moor (complete):** Seeing over and standing on walls, roofs, and cliffs (#206) and the charged jump (#207).

The story comes next. Until it is settled, names, history, and quest plots are placeholders.

---

## Limits and Non-Goals

- **Flat ground, for now.** Outdoor ground stays flat, and cliffs, ruins, and tall landmarks give the moor its shape. Hills and slopes would need new drawing support in `summa`.
- **Pure twitch melee.** Positioning, direction, and charge matter, while melee hits, blocks, and casts stay rooted in RPG rolls and fatigue. Bows are the exception: aim decides whether an arrow hits.
- **A world that scales to the player.** Danger depends on the place.
- **Randomized dungeons by default.** They are an option, and the standard game is the same for everyone.
- **Settled lore.** Names, history, and quest plots are placeholders until the story is decided.
