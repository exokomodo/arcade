# Ashmoor

A first-person RPG on a volcanic moor, written in `summa/scheme` for the Komodo engine. It's a spiritual successor to *The Elder Scrolls II: Daggerfall* and *III: Morrowind*: skills improve by use, quests advance through a journal, conversation uses keyword topics, and dungeons are built from seeded, generated maps edited by hand.

See [`DESIGN.md`](DESIGN.md) for the pillars, systems, and roadmap.

## Play

```bash
bazel run -c opt //ashmoor
```

Keep the `-c opt`: drawing a frame outdoors takes about 7 to 8.5 ms in an optimized build on an M2 Pro, and several times that without it. The open automap adds about 2 ms.

Type an optional seed on the title screen, then build your outlander across three columns: **Class** (6 presets, or **+ Custom Class** to build your own), **Race** (10 weird moor lineages, each with one thing only its body does and one real cost), and **Birthsign** (6 trade-off constellations). `Tab` on the title screen picks the world: **Standard World**, with the same dungeons for every player, or **Shifting Barrows**, which generates every dungeon from your seed. Default selection remains **Ashguard / Ashlander / The Wanderer**.

In Cinderfell, seek out **Ilsa Marrow** (north, *The Ember Reliquary*), **Orlo the Bone-Graft** (west, grafting bench & weapon shop), **Mirella the Odd-Broker** (east, mending potions & odd rumors), and **Brother Barnaby** (by the shrine, falling stars & cosmic lore).

Vel Aruun Barrow opens off the south of town. The road leaves by the east and west gates, and signposts along it name what lies in each direction, including a second dungeon, **Skarn Kiln**, to the northeast. Seven landmarks stand tall enough to steer by, and each has a dungeon under it. With Vel Aruun and one more far from any road, that makes nine, each with a treasure found nowhere else. Wild creatures keep to their own ground between them.

Beyond lie ten regions, each with its own creatures: mildest around Cinderfell, deadliest in the Burn. Camps, wells, huts, and other stops stand along every road, with something at each worth taking, and nowhere on dry land are you more than a minute's walk from something to find. There are 25 more settlements, from hamlets to the cities of **Pallor**, **High Cairn**, and **Saltmouth**, and over a hundred dungeons. Every house can be entered, and everything in it belongs to somebody. Ask people who rules there. A signpost in each settlement points to the nearest two. The first two are signposted at Cinderfell's end of the road. **Hushwick**, west in Heatherback, teaches Sneak, Armor, and Acrobatics, and sells potions, brewing, and spellmaking. **Brinehook**, southeast on the Salt Strand, teaches Spear, Marksman, and Athletics, and has a graft bench, potions, and brewing.

You can also leave by either gate and just walk. Sixteen small places lie out on the moor, among them camps, ruins, shrines, standing stones, lone houses, and hidden caches. The screen names each one when you first come to it, and the map (`M`) marks it from then on. Travelers on the road will tell you which way the nearest ones lie. Five kinds of plant grow outdoors for brewing, and grow back three days after you gather them. The restless dead sleep by day, and most hunters sleep by night.

### Features

- **Directional & Charged Combat:** Attacks select `Chop` (standing), `Thrust` (moving forward/back), or `Slash` (strafing). Hold Left Click to charge damage and stamina, or tap for a quick strike. Block incoming blows with `B` or Right Click.
- **Jumping:** `Space` jumps with the speed you left the ground at, for a little fatigue. Acrobatics and Strength carry you higher and farther, a heavy load less so, and *Icarian Vault* adds to it. Jump floor traps, mind the barrow's low ceilings, and expect a long fall to hurt.
- **Leaping:** Outdoors, hold `Space` to charge a leap and let go to fly the way you face. A meter shows how far you would go and how far you could. Acrobatics sets both the distance and the time it takes: 6 tiles in half a second at 25, and 1,280 tiles, half the moor, in 20 seconds at 100. A leap costs fatigue by its length, bends a little as you steer, and lands softly unless *Icarian Vault* or a tower added to it. Opening a menu cancels it.
- **Heights:** Outdoors, get high enough and you can land on walls, roofs, and cliffs, walk about on them, and see over them. The higher you are, the farther you see.
- **Bows:** Hold attack to draw, release to loose, or block to lower the bow. Arrows fly to the crosshair and drop with distance, so aim high at far targets. An arrow that touches its target always hits; Marksman adds damage and draw speed, and a shot loosed while sneaking unnoticed does double damage.
- **Arrows:** Each shot spends an arrow, and a bow without any will not draw. Bone, iron, mandible, gulp-bile, and black-glass arrows differ in damage, weight, and price, and some carry a trait such as `caustic`. Ready another kind with `T`, or from the Misc tab. Misses lie where they landed, and about three in five that hit can be taken from the body with `E`. Orlo sells bundles of ten below his weapons, and more lie in the barrow. Characters who start with a bow get a full quiver.
- **Lovecraftian Bestiary & Organ Harvesting:** Vel Aruun Barrow spawns Gulp-Hounds, Chitin-Stalkers, Lantern-Maws, Mire-Shoggoths, Sunken Thralls, Pale Choirists, Ocular Sentinels, and The Hollow Choir alongside the Barrow-Wight. Hounds pounce, maws and shoggoths spit bile, sentinels loose gaze orbs, and choirs sing a hymn you can Stagger or outrun. Press `E` near slain corpses to harvest organs.
- **Organ-Forged Living Weapons:** Bring harvested hilts, edges, and catalysts to Orlo to graft custom living weapons (or buy weapons with marks); the bench compares the graft with your equipped weapon as you swap parts. First-person view renders your equipped weapon directly from its modular pixel-art rows—a `gaping-maw` hilt literally clamps onto the blade in its toothed gullet, chomping shut as you swing or leech, while eyes dart and glands pulse—and living traits (`leech`, `bleed`, `true-sight`, `siphon`, `caustic`, `whisper`) fire on hit.
- **Readable Combat:** Aim at a living creature within seven tiles to see its name, health bar, and knocked down, staggered, frenzied, or winding badges under the compass. Hits, dodges, blocks, staggers, leeched life, and fully charged `CRIT` strikes pop up briefly by the reticle.
- **Whimsical Spellbook (12 Spells):** *Cinder Dart*, *Gulp-Bile Bolt*, *Mend Flesh*, *Icarian Vault*, *Mark*, *Recall*, *Detect Horrors*, *Whisper-Veil*, *Maddening Murmur*, *Unlatch*, *Beckon Hand*, and *Feather-Stride*.
- **Custom Spellmaking:** Ask Brother Barnaby to *Craft Custom Spell*: name it, weave 1–4 effects with your own magnitude, duration, and range, and pay in marks (better standing with the Deep-Watchers lowers the price). Every effect of a spell fires when cast, and crafted spells are saved with your chronicle.
- **Persuasion, Haggling & Trainers:** *Admire*, *Taunt*, or *Bribe* anyone you talk to; Personality and Mercantile decide how it lands, and each person's disposition moves their own prices. Name your own price with `A` / `D` at Orlo's shop or over Mirella's potions, but a refused offer costs goodwill. Ilsa, Orlo, Mirella, and Barnaby each teach three skills for marks and two hours a lesson, up to their own level.
- **Armor, Inventory & Organ Alchemy:** Equip light/medium/heavy/chitin armor sets across helm/cuirass/greaves/shield slots with encumbrance and block bonuses. Hover an item to compare it with what you wear, double-click to equip, unequip, or drink it, or drag it onto or off the paper doll. Press `I` (or visit Mirella) to manage gear and distill harvested barrow organs into potent potions with whimsical Lovecraftian side effects.
- **Wear & Repair:** Weapons wear as they land blows, and armor and shields as they take them. Past half worn they start to do less. Mend them on the *Repair* tab at Orlo's bench.
- **Souls & Enchanting:** Buy a soul jar from Brother Barnaby and carry it, empty, when you kill a creature: its soul goes in. He uses the soul to enchant a weapon with *Embers*, *Rot*, or *Thirst*, or armor with *Mending*, *Cinders*, or *Long Breath*. Each use spends a charge, and another soul puts charges back. The healthier the creature was, the stronger its soul.
- **Books:** Eight books lie about in houses and in the Tollhouse. Read one from the inventory's Misc tab with `Enter`. Five of them teach a skill the first time.
- **Daily Routines:** Townsfolk work by day, wander near home in the evening, and sleep from about ten until five. They walk where you can see them. Shops, lessons, guild stores, and paid travel close from 20:00 to 6:00, and someone asleep sees no crimes. Press `E` to wake them.
- **Houses to Walk Into:** Every house in Cinderfell has a door, and rooms, stairs, or a cellar behind it, with beds, shelves, barrels, and chests to go through. Orlo locks his door by night and Mirella hers by day: find the spare key a neighbor keeps, pick the lock, or cast *Unlatch*. What you change inside stays changed.
- **Loose Items & Clutter:** Weapons, armor, organs, potions, keys, and clutter such as plates, candles, and tools lie on floors, tables, and shelves, each drawn as itself and taken on its own. Look at one to see its name, weight, and value. Drop anything you carry with `X`, or the whole stack with `R`, and it stays there, saved in every place. Orlo buys clutter for a few marks, so weigh what you haul.
- **Sneaking & Theft:** Press `Z` to sneak: slower and quieter, and noticed from nearer the better your Sneak skill. Things in houses and at the stalls belong to someone, and the prompt says *Steal*. Get seen and the owner, or their whole guild, thinks less of you. Orlo will not buy stolen goods, but the Quiet Hands will. Sneak up behind someone and press `E` to pick their pocket.
- **Crime & Bounties:** Trespass, theft, assault, and murder each add to your bounty, but only if somebody sees you do it: facing you, near enough, and with no wall or closed door between. Do it in the dark, behind their back, or with nobody left to tell, and it never happened. Each settlement keeps its own bounty, and people talk about it. Guards walk the streets, and one who spots you lets you pay, serve the time (which costs you skill and anything stolen), or fight.
- **Joinable Factions & Branching Quests:** Swear into any of eight guilds, from hearth-priests and surgeons to fighters, mages, thieves, traders, and very polite killers, by asking Ilsa, Orlo, Barnaby, or anyone in a guild hall. Each has at least eight quests that lead to its top rank. Cross-faction dispositions shape merchant prices, rank promotions require skills/attributes/reputation, and the largest quests send you to a glowing shrine to *Burn*, *Spare*, or *Harvest* what waits there before you report back for your reward. Six of the fourteen shrines are in Vel Aruun Barrow. The other eight lie across the moor.
- **Rival Guilds:** Every guild has one it cannot stand. Rise in the wrong one and doors close in the other. Two pairs are sworn enemies, and you can finish only one guild of each. The Quiet Hands buy stolen goods, and will lose the record of a bounty for half its price.
- **Guild Halls, Duties & Rank:** Each guild keeps a hall in Cinderfell and at least one more elsewhere, and the three oldest have them in many towns. Its people order you about while you are below them, and defer to you once you are above. Several of them in each hall have duties that come round every three days: slay, fetch, scout, or carry word to another hall. Every rank takes more off prices and lessons and opens better goods in the stores. The first opens the members' floor and its supply chests, the second a bed you wake from stronger, the third a chest of your own, and the fourth the inner room. Get caught stealing from the guild, trespassing in its hall, or harming its members, and you are suspended. Do it again and you are expelled, though trespassing alone never goes that far. A senior member will take amends, twice.
- **Directions, not markers:** Whoever gives a quest tells you the way by roads and landmarks, and your journal (`J`) keeps their words. The map never shows where a quest leads.
- **Paid travel:** Yarrick Longshank in Cinderfell, Nettle Longstep in Hushwick, Captain Morwen Skate in Brinehook, and someone in every city and a few towns will take you to any of the others. The trip costs marks and takes hours, more of both for a longer way.
- **Multi-Level Descending Crypts & Interactivity:** Descend through three cached, scaled crypt tiers — **Sunken Ossuary** (Depth 1), **Whispering Catacombs** (Depth 2), and **Abyssal Nave** (Depth 3). Find each tier's Crypt Key to open its locked door, pick locks (or cast *Unlatch*) on doors and treasure chests, detect and disarm eldritch traps (`maw-snare`, `ichor-vent`, `whisper-eye`), and reveal cracked secret illusion walls hiding bonus loot.
- **Persistent Atomic Save / Load:** Quick-save (`O`) and load (`L`) full character, inventory, armor, brewed potions, grafted weapons, organs, factions, journal, Mark/Recall, crypt depth, and everything changed in town and the crypts (slain foes, opened locks, traps, secrets, loose items, automap) to `$HOME/.ashmoor-save.scm`. Save files are never auto-loaded on startup so runs stay deterministic.
- **Procedural Audio & Crypt Atmosphere:** Real-time synthesized swing, hit, `maw-chomp`, block, stagger, harvest, graft, spell, footstep, and deep subterranean drone cues via `km/play-tone`, with depth-graded crypt fog and lighting. Toggle mute anytime with `V`.
- **Flagstone Floors & Sconce Light:** Floors recede in depth-graded stone courses that scroll as you walk. Flickering wall sconces (amber, then mossy green, then cold cyan as you descend), the Ember Reliquary, and the Hearth Shrine light nearby walls and creatures, with darkness between the pools.
- **Responsive Fullscreen Layout:** The raycaster, z-buffer, horizon, first-person weapon, automap, HUD, and menus dynamically scale to the active window size while preserving exact `960x540` geometry for deterministic smoke testing.
- **Hearth's Warmth:** Press `E` at the Hearth Shrine in Cinderfell once every 12 in-game hours to cure trap statuses and potion side effects, restore health, fatigue, and magicka (unless stunted), and gain a brief ward. Returning the Ember Reliquary makes the ward stronger and longer.
- **People, Not Props:** Townsfolk have a species, guild, home, health, and an opinion of you. They turn to face you when you talk, and anyone will tell you their name, their trade, about their town, the way to nearby places, and the latest rumor. Attack one and they fight back or run; kill one and they stay dead, services and all, with a warning if a quest needed them. Search the body with `E`.
- **Old Grudges:** Every species has an opinion of every other, and of you. It shows in greetings, prices, who will not serve you, and what a guild asks before it swears you in. Cinderfell is split into quarters, people mutter about their neighbors, and two of them will tell you two histories of the same winter. Your deeds raise or lower your standing with a whole people, listed on the character sheet (`C`).
- **Ten Species:** From waist-high, moth-eyed Lantern-Children to slabs of walking stone, each has its own shape, size, and body. The same rules serve you and the people you meet: quills prick whoever strikes them, slick skin sheds blows, and a Lantern-Child who chases you at night still sees you.
- **Town by Day & Night:** House windows glow a flickering amber from dusk to dawn, and the townsfolk breathe and shift where they stand.

### Controls

| Key | Action |
|---|---|
| `W` `S` / `↑` `↓` | Walk forward and back (in menus: move selection) |
| `Shift` | Hold while moving forward to sprint until fatigue runs out |
| `Z` | Sneak, or stand up again |
| `A` `D` | Strafe (in chargen/graft/alchemy: switch column or cycle part; when trading: lower or raise your offer) |
| `←` `→` / Mouse | Turn & look (click once to capture mouse) |
| `Space` | Tap to jump, or outdoors hold to charge a leap and let go (in menus: confirm) |
| Left Click | Tap to swing, or hold to charge directional strike; hold to draw a bow and release to loose it (in menus, click rows, tabs, and buttons; every menu works by mouse, and colored keywords in replies ask about their topics) |
| `B` / Right Click | Block incoming strikes, or lower a drawn bow without loosing |
| `1`–`9` / `0` / `[` `]` / Scroll wheel | Select active spell (`0` = *Unlatch*); in menus the wheel scrolls long lists |
| `F` / `H` | Cast active spell / quick-cast *Mend Flesh* |
| `E` | Talk (while sneaking: pick their pocket), take or steal loot, open chests and barrels, harvest or search a corpse, pick lock, disarm trap, examine quest shrine, warm yourself at the Hearth Shrine, reveal secret wall, use doors/stairs |
| `X` | Cycle equipped weapons (in the inventory: drop one of the selected item) |
| `T` | Ready the next kind of arrow |
| `Q` | Drink a potion of mending |
| `R` | Rest (8 hours, though something may wake you early out on the moor; triggers level-up when ready; in the inventory: drop the whole stack) |
| `I` | Open / close Inventory & Organ Alchemy |
| `M` / `J` / `C` | Automap / journal / character sheet |
| `-` / `=` | Zoom the open automap out / in, on maps too large to fit |
| `O` / `L` | Quick-save chronicle / load chronicle |
| `V` | Toggle audio mute (`[MUTED]` badge on HUD) |
| `Tab` | Choose the standard world or Shifting Barrows on the title screen; switch tabs in Orlo's Bench & Shop or Inventory (or close menus) |
| `Esc` | Release mouse; pause / close panel |
| `~` | Open / close the [console](../README.md#console) |

## Edit the outdoors

Start the game with `bazel run -c opt //ashmoor`, press `~`, and type `(editor)`. The game stops, and the [world editor](../third_party/summa/komodo/DOCS.md#world-editor) opens where you stand, in a view that flies anywhere, through walls and up to any height. `Tab` switches to a flat map. The engine's guide lists the keys.

- **Paint** ground of every kind, roads, water, lava, doors, and walls of each height, and **place** people, townsfolk, residents, guards, items, marks, potions, furniture, creatures, signposts, inscriptions, campfires, chests, plants, landmarks, small places, settlements, empty sites, and the start of a new game. A creature stays within the circle drawn around it when it is selected. The panel on the right changes the selected one.
- **Check**, in the *Moor* section of the left panel, lists what is wrong: places that cannot be reached, things inside walls, doors away from their tile, and missing properties. Click a problem to go to it.
- **Try here** closes the editor and puts you on the ground at the camera. **Close** leaves you where you were. Either way the game has the changes at once. What you took, killed, or opened stays that way, and your saved chronicle is not touched.
- **Save** writes both files below in the source tree. It refuses a world that the game could not load. If the game was not started with `bazel run`, the editor cannot find the source tree, and says so.

The outdoors is in [`maps/moor.dronb`](maps/moor.dronb), in the engine's [world format](../third_party/summa/komodo/DOCS.md#worlds). The game loads this binary file. [`maps/moor.dron`](maps/moor.dron) is a text copy for reading diffs, and `world_file_test` fails when the two differ. After changing one by hand, make the other from it:

```bash
bazel run //:komodo -- dron "$PWD/ashmoor/maps/moor.dron" "$PWD/ashmoor/maps/moor.dronb" # text to binary
bazel run //:komodo -- dron "$PWD/ashmoor/maps/moor.dronb" "$PWD/ashmoor/maps/moor.dron" # binary to text
```

[`moor.sld`](lib/ashmoor/moor.sld) lists the kinds of entity and their properties, and `char->tile` and `char->height` in [`world.sld`](lib/ashmoor/world.sld) say what each character of the ground is and how tall it stands. `region_test` checks that every entrance, landmark, signpost, and creature can be walked to, that landmarks show from the road, and that signposts point the right way. A `person` has lines, lessons, or services of their own, from a row in [`people.sld`](lib/ashmoor/people.sld), so there is exactly one of each. `townsfolk` and `guard`s need no row. Townsfolk's `:service` and `:lesson` say what they sell and teach, the latter up to ten times their `:level`. One within a settlement's `:radius` lives there, and anyone else belongs to Cinderfell. Saves refer to an entity by its `:id`, so move things freely, but never change an ID or give an old one to something new.

A region's `:danger` in [`maps/regions.dron`](maps/regions.dron) says how bad it is. Roads into one at 3, and the doors of the deepest dungeons, need a signpost by hand whose text has *Beware* and the name. `danger_test` finds any that lack one.

[`editor.patch`](editor.patch) is what Ashmoor adds to the engine's editor when it is built. If an engine update makes it fail to apply, redo it against the new `editor.sld`.

What the species think of one another, who lives in which quarter, and the history they argue about are in [`maps/species.dron`](maps/species.dron), a text file the game reads directly. [DESIGN.md](DESIGN.md) explains its sections.

### Dungeons and buildings behind doors

Pick **Dungeon** in the editor and click a wall. The entrance takes the face you clicked, or the nearest one, and there is a dungeon behind it at once. **Turn** faces it to the next side, and dragging moves it to another wall.

- **Try it:** the inspector sets its name, theme, seed, levels, and danger, where 1 is like the top of Vel Aruun and 3 like the bottom. A small map of each level is under the inspector. **Next seed** and **Random** change the seed, and the maps follow.
- **Bake** turns what the seed made into maps to edit. After that the seed, theme, and danger no longer change the maps. **Rebake** makes them again, after asking, and undo brings the edited ones back.
- **Edit level 1** and so on open a baked level in the same editor, with rooms to paint and creatures, chests, traps, locks, and loot to place. The quest anchors, such as `boss-room`, are blue markers to drag. **Check** and **Try here** work inside too, and **Back to the moor** returns. Stairs down, locked doors, and secrets each need both the tile and the entity.
- **Building** is a house door with rooms behind it, laid out like one of Cinderfell's houses, or as a cottage, longhouse, shop, tavern, manor, or guild hall, until you bake it. A **Resident** placed on its doorstep lives inside, and owns the building if its owner is `resident`. A guild hall in a settlement that `hall-staff` in [`people.sld`](lib/ashmoor/people.sld) lists for its owner comes with its people.
- The doors that were there before, to Vel Aruun and the others and to the houses in Cinderfell, open the same way. Their maps are always baked, so they have no seed.

**Save** in either editor writes the moor and every changed map, as `maps/dungeon-<entity ID>-<level>.dron` or `maps/building-<entity ID>-<floor>.dron`, and deletes the maps of a dungeon that is gone. **Load** inside reads only that level.

## Generate the moor

Beyond the region around Cinderfell, the outdoors was generated from [`maps/regions.dron`](maps/regions.dron), a list of regions with their ground, cliffs, landmarks, and creatures. It also says what is in each settlement, names the dungeons, and lists the stops to put beside roads and the finds to put everywhere else. The map that ships used seed 204. To change it, edit the list and run:

```bash
bazel run -c opt //ashmoor:generate -- 204
```

This takes about a minute and writes `moor.dronb`, `moor.dron`, and `moor-generated.dronb`. The last one records what the generator made. On the next run, whatever differs from it was changed by hand, and stays: painted tiles, and entities that were added, changed, or removed. Commit all three files together, and never edit the record.

The areas under `:hand-made` in the list are never written to, and the roads that reach their edges are carried on to the rest of the moor. Where the list has a number of settlements or dungeons in place of rows, `site` entities mark the room left for building. They show in the editor as *Empty site*, and not in the game.

## Edit the dungeons

The [world editor](#dungeons-and-buildings-behind-doors) opens these as well. Each dungeon level and each floor of a house is a text map in [`maps/`](maps/), the same for every player, except that Shifting Barrows generates the dungeons. To replace a dungeon's with a newly generated level, give the dungeon's ID, a seed, and a depth:

```bash
bazel run //ashmoor:bake -- vel-aruun 42 1 --force
```

`-- all` bakes every level that has no map yet, which a dungeon new to the list needs. Without `--force` it never overwrites a map. Run it with no arguments for the list of dungeons. Then edit the map by hand and run `bazel test //ashmoor:game_map_test //ashmoor:buildings_test`, which checks that everything can be reached. [`game_map.sld`](lib/ashmoor/game_map.sld) explains the characters and entities.

## Test

```bash
bazel test //ashmoor/...
```

Most tests play on the 256x256 tiles around Cinderfell alone, cut from the real map, so that they stay quick and can use positions measured from its corner (`CINDERFELL` in [`BUILD.bazel`](BUILD.bazel)).

`moor_test` runs on a 2,560x2,560 map with 10,000 creatures, 10,000 items, and 400 people. To check it against the time budgets as well, on a machine that is otherwise idle:

```bash
bazel test -c opt //ashmoor:moor_test --test_env=ASHMOOR_PERF=1 --test_output=all
```

Every library under [`lib/ashmoor/`](lib/ashmoor/) has a headless test in [`tests/`](tests/). `game_test` exercises the core quest, directional combat, organ harvesting, grafting, weapon shopping, whimsical spells, and townsfolk; `jump_test` covers jumping, falls, and landing; `leap_test` covers the charged leap at every skill level, and `leap_landing_test` where it can come down; `custom_class_test` covers the class creator; `game_modules_test` covers the crypt, trade, and save libraries behind `(ashmoor game)`; `rpg_systems_test` covers armor, alchemy, and factions; `editor_test` covers the world editor's views, check, and saving, and what the game gets back from it (`editor_smoke_test` replays an editing session with the mouse); `dungeon_editor_test` covers making, baking, editing, saving, and entering dungeons and buildings in the editor (`dungeon_editor_smoke_test` does it with the mouse); `guilds_test` covers guild standing, discounts, duties, and rivals, and joins the guilds in many orders to prove that none leaves a quest stuck; `guild_quests_test` finishes every guild's quests on the whole moor, and covers stolen goods, cleared bounties, and rivals there; `guild_halls_test` takes a character from joining to the top of each guild on the whole moor, and another through suspension, expulsion, and amends; `place_test` covers the place table and quest anchors; `buildings_test` walks through every door and floor of every building and checks that everything inside can be reached; `people_test` covers adding, fighting, killing, and saving people; `game_map_test` covers baking, loading, and the maps that ship with the game; `dungeons_test` covers what sets the nine dungeons apart and goes into and out of each; `species_test` covers creating, saving, and loading every species, and what each trait changes for the player and for people; `save_v3_test` covers converting older saves; `quest_site_test` covers the in-crypt quest shrines; `directions_test` checks the directions that quests give against the map, and follows them; `travel_test` pays for a trip from each settlement to each other one; `hearth_shrine_test` covers the town shrine's blessing; `town_draw_test` covers window light and how townsfolk idle, face, and fall; `topics_test` covers learned topics and the conversation transcript; `attitudes_test` covers what species think of one another, standing, refusals, guild entry, quarters, and history, and plays every species through every settlement to prove that nothing essential is locked; `lines_test` covers lines shared by species, guild, and place, and `lines_ask_test` asks everyone in a game about everything they offer; `gear_test` covers wear, repair, souls, enchanting, and books; `routine_test` covers where people are at each hour, how they get there, sleep, and closed shops; `social_test` covers persuasion, haggling, and trainers; `menu_mouse_test` and `menu_draw_test` cover menu clicks, hit-rect layout on every menu, hover highlights, mouse-look recapture, the scroll wheel, and the inventory's tooltips, double-clicks, and drags; `loose_items_test` covers taking, dropping, selling, and saving an item of every kind; `item_art_test` covers their art and the inventory's Misc tab; `sprint_test` covers sprinting on Shift; `theft_test` covers sneaking, shots from hiding, owners, witnesses, stolen goods, and pockets; `bounty_test` commits each crime in and out of sight, and covers guards and arrest; `wander_test` walks a new game out of Cinderfell and covers small places, plants, travelers, sleeping creatures, and resting outdoors, and `map_marks_draw_test` covers the places marked on the map, and that quests are not; `grid_test` covers finding things by area; `heights_test` covers standing on roofs and cliffs, falling off them, and the view from above; `generate_test` covers the generate command: that it makes the same map twice, joins everything, puts stops by the roads and creatures away from them, and keeps edits; `whole_moor_test` checks the map that ships, from walking to every site to a new game and burning lava, with something to stop for along every road, different creatures in each region, and people, services, and lessons in each settlement; `danger_test` covers danger that goes by place and not by level, the signs and people that warn of it, and unique loot that never moves; `region_test` covers the moor around Cinderfell, from walking to both dungeons to its signposts and wild creatures; `large_map_test` covers updates near the player, haze, wall heights, and the automap on a 256x256 map; `graft_compare_test` covers the Graft Bench's weapon comparison and its text fit; `crypt_save_audio_test` covers multi-level crypts, locks, Crypt Keys, traps, secret walls, full save/load round-trips, and audio cues; `ranged_combat_test` and `bow_draw_test` cover bows, arrow flight, and how they are drawn; `arrows_test` covers choosing, spending, breaking, recovering, buying, and saving arrows; and `smoke_test` replays [`tests/smoke.dron`](tests/smoke.dron) twice and requires identical frames (`custom_class_smoke_test` and `menu_mouse_smoke_test` do the same for the creator screen and mouse clicks).
