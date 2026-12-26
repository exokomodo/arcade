# Kaiju — Design Document

> Consolidates settled decisions across [exokomodo/arcade#4](https://github.com/exokomodo/arcade/issues/4) (`#5`–`#40`) and aligns them with the implemented pure Scheme libraries (`sphere`, `world`, `attack`, `army`, `rival`, `space`, `encounter`) and active follow-up tickets (`#55`, `#63`, `#65`, `#67`, `#69`, `#71`, `#73`).

## Concept, Tone & Core Pillars (`#4`, `#5`)

*Kaiju* is a single-player growth-and-exploration action RPG. You hatch roughly the height of a two-story building (8 m) outside a town on a spherical planet, eat and smash your way upward through six stages to 2,500 m+, fight militaries and rival monsters, customize your body in a Spore-inspired editor, and launch off into space to hop between five bodies of escalating gravity.

**Elevator pitch:** *Giant Clank's spherical-planet brawling scaled up into a full open-world solar system, paired with Spore-style creature building and RPG growth from 8 m to planet-dwarfing height.*

### Tone

Playful monster-movie weight and tactile scale discovery — dust clouds, deep footsteps, collapsing towers, fleeing vehicles, and dramatic rivals — without gore.

### Core Pillars

Each pillar exists to rule features in or out:

1. **You can always feel how big you are.** Every camera angle, stride rate, audio pitch, food threshold, enemy roster, and planetary curve exists to make scale legible by comparison.
2. **The planet is a real sphere you can walk all the way around.** No flat levels, no invisible walls, and no pole singularities — every world is a true ball with radius-driven gravity.
3. **The monster is yours, and its shape matters.** Body proportions, modular parts, and breath elements visibly transform both the silhouette and how the creature moves and fights.
4. **Your choices build a character.** Size, modular parts, molt perks, and use-based mastery each own one distinct layer of progression.

### Touchstones

| *Ratchet & Clank* Giant Clank levels | *Kaiju* |
| --- | --- |
| A tiny planet | Larger open-world planets, and five bodies of different radii |
| Giant from the start | Grows continuously from 8 m to 2,500 m+ (taller than Home's radius) |
| A fixed character | Player-designed creature with parts, paint, stats, perks, and mastery |
| A minigame inside another game | The whole game, including piloted spaceflight between planets |

*Spore* is the touchstone for the creature editor and shareable build recipes.

### Session Shape & Scope

- **Full campaign target:** 6–10 hours from hatching to the Stage 6 ending, with optional post-ending New Game+ egg inheritance.
- **First 15 minutes (`#32`):** Open with the globe curving down to the egg outside the first town, quick-customize form and palette, learn WASD/eating/smashing with zero text wall, reach visible growth within 5 minutes, and trigger the first army skirmish or 25 m rival within 10 minutes.
- **Out of scope for v1:** Multiplayer, online creature-sharing servers, and mobile ports.

---

## Tilted 30° Overhead Camera & Rudimentary 3D Rendering (`#8`, `#9`, `#35`)

### Camera Geometry (`(kaiju sphere)`)

One camera serves the entire game from 8 m streets to interplanetary flight:

- **Tilt:** 30° from straight down (`cos(π/6)`, `sin(π/6)`), showing rooftops, backs, shadows, and enough vertical facade to sell height and jumps.
- **Field of view:** 40° vertical FOV (`tan(π/9)`).
- **Ground framing:** Distance `6.0 × camera-h + 1.2 × hang`, where `camera-h` eases smoothly toward true height (`rate = 2.5`) while the drawn body eases faster (`rate = 6.0`).
- **Space framing:** Blends continuously via `spaciness` (`0 → 1`) to `10.0 × camera-h` with a `1.8 × camera-h` forward lead so incoming asteroids and space kaiju stay readable.
- **Orientation:** Screen-relative movement. Turning is strictly player-driven (`Q` / `R`); the camera never snaps to north and never flips at the poles.
- **Mouse aiming:** Screen-space rays intersect the tangent ground plane at the kaiju's foot radius (`aim-angle` in `(kaiju attack)`), requiring no pointer capture.

**Scale payoff on 2 km Home:**
- **8 m:** Flat-feeling neighborhood; roofs fill the frame.
- **~250 m:** The curved planetary horizon enters the top edge of the screen — matching the exact height needed to break free of Home.
- **2,500 m:** The entire globe reads as a small ball beneath the kaiju.

### Rudimentary 3D via Komodo 2D Calls (`#9`)

Komodo exposes 2D drawing primitives (`km/triangle`, `km/circle`, `km/rect`). All 3D rendering runs camera-relative to preserve floating-point precision across kilometer-scale worlds:

1. `(project cam p)` transforms a world point into `#(screen-x screen-y pixels-per-meter)`. Points closer than `0.5 m` depth return `pixels-per-meter = -1.0` (clipped).
2. `pixels-per-meter` grows closer to the eye, doubling as the far-to-near depth-sort key.
3. Draw order: sky/space backdrop & atmosphere halo → visible ground patches → shadows → depth-sorted buildings, props, vehicles, rivals, player, and dust puffs.
4. Occluding geometry fade / silhouette outline keeps small kaiju readable among taller skyscrapers.

### Visual Direction & Size Cues (`#35`)

- Flat-shaded geometry with strong top-down silhouettes and a limited palette per planet (`home-look`, Ember, Frost, plus Cairn and Pelagos).
- Directional sun vector `#(0.55 0.6 0.58)` (normalized) shades terrain and sides; walking around a sphere naturally cycles between day and night.
- Scale cues: dust puffs rising and settling slowly, shrinking ground detail tiers as cells are outgrown, atmospheric halo transitioning into black space, and distant props fading seamlessly rather than popping.

---

## Spherical Gravity, Tangent-Frame Movement & Planet Terrain (`#7`, `#10`, `#12`, `#14`, `#15`)

### Equal-Density Planet Sizing Rule (`#7`, `#27`)

All worlds share the constant density of Home ($R_0 = 2{,}000\text{ m}$, $g_0 = 10\text{ m/s}^2$). Surface gravity therefore scales linearly with planet radius:

- `pull` = $R / R_0$
- Surface gravity: $g(R) = g_0 \cdot (R / R_0)$
- Gravitational parameter: $GM = g_0 \cdot (R / R_0) \cdot R^2$
- Surface escape speed: $v_{\text{esc}}(r) = \sqrt{2 GM / r}$

### Tangent-Frame Movement (`(kaiju sphere)`)

Orientation is never stored as latitude/longitude. Instead, a **frame** is an orthonormal pair `(up . ahead)` on the unit sphere, with `right = ahead × up`:

- `frame-walk` moves `angle` radians along the great circle toward unit screen direction `(mx, my)` and parallel-transports `ahead` along the sphere.
- `frame-turn` rotates `ahead` in the local tangent plane around `up`.
- Poles are completely ordinary points with no gimbal lock, snapping, or spin.

### Physics Split (`#10`)

- **Kaiju locomotion:** Kinematic surface follower anchored to `terrain-radius` or building/rock roofs via `floor-radius` (`step-up = 0.2 × height`). Walking off a roof triggers a free fall; standing on a tall building protects from ground level until damaged.
- **Vertical flight / jumping:** Radial velocity-Verlet integrator (`fall-step`, $a = -GM/r^2$) with altitude-accelerated time dilation during high arcs so near-escape jumps feel brisk rather than dragging.
- **Dominant body rule:** One planet's gravity applies at a time; in space, the active body swaps cleanly at the halfway point while both planets are out of view.
- **Future rigid bodies:** Loose debris, thrown boulders, and vehicles can adopt `spitball` rigid bodies with capped counts and per-body radial force if needed beyond analytic math.

### Seeded Cube-Sphere Quadtree Terrain (`(kaiju world)`, `#12`)

- **Topology:** Six equal-angle cube faces projected onto the unit sphere eliminate polar pinching.
- **Streaming:** Lazy quadtree nodes are created on first visit and cached in memory. Per-frame creation is capped at `split-budget = 12` (unlimited only on frame 0) so new ground refines over a few frames with zero stutter.
- **Cell resolution:** Finest level is `max-level = 9 + ceiling(log2(pull))`, keeping finest ground cells roughly ~6 m across on every planet regardless of radius.
- **Terrain & climate:** Deterministic integer `hash` feeds sums of sine waves for hills, continents (added for planets larger than Home so orbital views read as landmasses rather than noise), and climate zones (water `sea = -20 m`, shore, temperate, forest, desert, polar ice above `|y| > 0.9`, mountains above `42 m`). `make-world` takes an optional theme (`moon`, `temperate`, `ocean`, `volcanic`, `glacial`) that reshapes those hills and picks the props: craters, domes, and antennas; ocean and islands; calderas and spires; snow ridges and crystals.
- **Real-size props:** Buildings, cars, trees, cows, and rocks keep their real-world heights on every planet. Bigger worlds hold *more* towns and terrain (`round(12 × pull²)` dry-land towns), never oversized houses.

### Cities & Destruction (`#14`)

- **Crush threshold:** `crush-ratio = 0.75`. Anything whose current height is `≤ 0.75 × player-height` is immediately edible/crushable on contact.
- **Blocking & knocking down:** Taller buildings and rocks block movement (moving away is always permitted so growth never traps the player) until attacks or breath reduce their height into edible range.
- **Regrowth:** Eaten/destroyed props revive after `regrow-seconds = 60.0` once the player is more than `2.0 × height` away (persisted planet deltas track major destruction across visits under `#37`).
- **No gore:** Towns read through stylized architecture, rubble puffs, and vehicle defense waves.

### Globe Navigation, Biomes & Landmarks (`#13`, `#15`, `#71`)

- **Planned globe minimap (`#71`):** Orthographic spinning-globe widget displaying player position, explored biomes (farmland, forest, coast, desert, polar cap, volcanic highlands, capital city), towns, landmarks, and rival markers with proper polar handling.
- **Screen-edge arrows:** Always-legible off-screen pointers along the viewport border — **gold** for the space destination, **red/orange** for active army threats, and **purple** for the planet's rival kaiju.

---

## Size Stages, Eating/Digestion Pacing & Escape-Velocity Formula (`#6`, `#22`, `#27`)

### Stage Table (`stage-of` in `(kaiju sphere)`)

Height grows continuously between molt thresholds. Walking speed scales with the square root of height, $v_{\text{walk}}(h) = 2.83 \sqrt{h}$ m/s (with `sprint = 2.5×`), preserving heavy silhouettes while covering more planet per step.

| Stage | Height Range | Base Walk Speed | Sprint Speed | 2 km Home Lap (Walk) | Typical Prey | Unlocks & Notable Threats |
| --- | --- | --- | --- | --- | --- | --- |
| 1 | 8 – 24.9 m | 8.0 m/s | 20.0 m/s | ~26 min | Cows, cars, cottages, small trees | Hatching form; tanks respond to alert |
| 2 | 25 – 79.9 m | 14.2 m/s | 35.4 m/s | ~15 min | Mid-rise buildings, mature trees, tanks | Rivals appear; helicopters join army; moon escape at 62.5 m |
| 3 | 80 – 249.9 m | 25.3 m/s | 63.3 m/s | ~8 min | Towers, big rocks, helicopters | Jets join army; horizon nears view |
| 4 | 250 – 799.9 m | 44.7 m/s | 111.9 m/s | ~5 min | Skyscrapers, ridges, army squads | Home escape unlocked (250 m); curved horizon visible; giant defense mechs |
| 5 | 800 – 2,499.9 m | 80.0 m/s | 200.1 m/s | ~2.6 min | Whole towns, cliffs, rival rulers | Ocean & Ember escape (1,000 m); Frost escape (2,250 m) |
| 6 | 2,500 m+ | 141.5 m/s | 353.8 m/s | ~1.5 min | Rival rulers, moon-wurm, colonies | Taller than Home's radius; endgame confrontation |

> **Orbital speed note (`#7`):** On 2 km Home ($g_0 = 10\text{ m/s}^2$), circular surface orbital speed is $\sqrt{g_0 R_0} \approx 141.4\text{ m/s}$, matching Stage 6 walking speed. Walking stays kinematically grounded on the surface; only jumping or sprinting over escape velocity launches into space.

### Eating & Digestion Pacing (`(kaiju army)`, `main.scm`)

Growth is buffered so a single crowded town never explodes height in seconds, while late stages keep accelerating enough to stay exciting:

- **Stomach buffer:** `stomach = 0.10` (pending fractional height gain).
- **Digestion rate:** `digestion = 0.011 / s` — nonstop eating roughly triples height every ~100 s.
- **Volume-based nutrition (`feed!`):**
  $$\text{gain} = \frac{0.4 \cdot (h/8)^{0.35} \cdot \max(1, h/80)^{1.9} \cdot \text{volume}}{3 h^3}$$
- **Healing from meals:** Eating restores `min(3.0, 150.0 × gain)` health immediately.
- **No hunger meter:** Eating is purely rewarding momentum, never punitive upkeep.
- **Frost pacing note (`#73`):** Late-stage nutrition and rock/prop density on 6 km Frost are tuned so climbing from 1,000 m to 2,250 m takes minutes rather than dragging.

### Height-to-Leave Formula (`#27`)

A player's legs push equally hard on every world: a full charged jump (`charge = 1.0`, `jump-bodies = 8.0`) launches at $v_{\text{jump}}(h) = \sqrt{2 g_0 \cdot 8 h}$. A tap is a small hop (`0.35 × pull` body heights).

Equating $v_{\text{jump}}(h) = v_{\text{esc}}(R) = \sqrt{2 g_0 R^2 / R_0}$ yields:

$$h_{\text{leave}}(R) = \frac{R^2}{8 R_0}$$

| Body Radius | Surface Gravity | Height Needed to Leave |
| --- | --- | --- |
| 1,000 m (Moon) | 5 m/s² (`0.5 g`) | **62.5 m** (~63 m) |
| 2,000 m (Home) | 10 m/s² (`1.0 g`) | **250 m** |
| 4,000 m (Ocean / Ember) | 20 m/s² (`2.0 g`) | **1,000 m** |
| 6,000 m (Frost) | 30 m/s² (`3.0 g`) | **2,250 m** |

- **Seamless launch & landing:** Crossing `2.5 × R` transitions directly into space travel with zero loading screen, easing up to cruise altitude `4.0 × R`. Near-escape jumps soar past the horizon and fall back gracefully. Arrival triggers a steered meteoric slam landing that crushes whatever lies underfoot.

---

## Modular Kaiju Editor, Animation & Character Stats (`#16`, `#17`, `#18`, `#19`, `#55`)

The editor (`C` / `Tab`) runs on an interactive turntable preview with unlimited undo, randomize, curated presets, and live claw, tail, and breath attack previews.

### Editing Surface

- **Body proportion sliders (4):** `bulk`, `legs`, `tail`, and `jaw` reshape both silhouette and derived stats.
- **Modular part slots (6 × 4 choices):**
  - `head` (jaws, horns, crests, armored skull)
  - `arms` (claws, crushers, scythes, bladed forearms)
  - `back` (dorsal plates, spines, **glide wings**, energy sails)
  - `tail` (whip, club, spiked, thruster fin)
  - `breath` (flame sac, frost core, plasma conduit, acid gland)
  - `legs` (agile runner, heavy pillars, leaping digits, quadruped stance)
- **Complexity budget by stage tier:** **6 / 9 / 12 / 15** points (plain cosmetic variants cost 0; stronger functional parts consume budget).
- **Paint palettes (3 channels):** independent color palettes for **hide**, **belly**, and **plates**.
- **When to edit:** Quick-create at hatching, free experimentation (repaint, part swap, perk respec) at nests, and expanded complexity budgets at molts. New parts unlock from devouring rivals, exploring planets, and completing quests.

### Stats, Glide Wings & Breath Elements

- Proportions and parts drive **speed**, **toughness / armor**, **melee reach & power**, **breath capacity**, and **presence** (intimidation/roar radius).
- **Glide wings** reduce effective fall rate, stretch jump hang time, and assist horizontal control and near-escape arcs.
- **Breath elements:**
  - `fire` — balanced sustained cone damage and burning structures
  - `frost` — slows rivals and chills hazards
  - `plasma` — high-energy concentrated beam punch
  - `acid` — armor/building-melting corrosion

### Procedural Animation (`#18`)

- Stride phase advances inversely with height (`5.0 × |pace| × dt / h`), keeping giant steps ponderous and small steps snappy.
- Custom geometry renders all equipped parts on both the player and distinct per-planet rival builds.
- Attack poses, bite dips, wind-ups, and breath emission anchors derive from body height and facing angle so any valid build animates cleanly.

---

## Combat, Damage, Defeat & Opposition (`#23`, `#24`, `#25`, `#26`)

### Player Combat Kit (`(kaiju attack)`)

- **3-hit melee combo** (Left click or `F`): `right` claw (`0.26 s`, `claw-ahead = 0.7 h`, `claw-reach = 0.42 h`) → `left` claw → `tail` spin (`0.45 s`, all-around `tail-reach = 0.8 h`).
- **Airborne slam:** Attacking in mid-air dives at `5-body` jump speed, emitting a shockwave of radius `0.9–1.4 h` scaled by fall duration.
- **Breath attack** (Right click or `E`): cone of length `2.4 h` (`in-flames-scaled?`), scaled by the build's breath length and width, as are the flames drawn. Gauge burns for `2.5 s`, pauses `0.5 s` after release, refills in `5.0 s`, and requires `0.2` level ("spark") to reignite.
- **Health & recovery:** `100` HP baseline. Staying unhurt for `calm-seconds = 6.0` heals `+3.0 HP/s`; eating also heals.
- **Defeat (`height-after-defeat`):** Loses 20% height floored at the current stage boundary (`8 / 25 / 80 / 250 / 800 m`) — **never drops a stage**. Ground defeat wakes at the egg; space defeat wakes on the departure planet with full planet state preserved.

### Army Escalation (`(kaiju army)`, `#25`)

Wrecking buildings and cars raises `alert` (`0.0 → 5.0`, decaying after 6 s calm). Desired active units: `floor(1.7 × alert)`.

| Height | Active Unit Roster |
| --- | --- |
| `< 25 m` | Tanks (ground, close in & hold range) |
| `25 – 79 m` | Tanks, Helicopters (circling mid-altitude) |
| `80 – 199 m` | Tanks, Helicopters, Jets (high-speed strafing passes) |
| `200 m+` | Helicopters, Jets |
| `250 m+`, alert `≥ 3.5` | One giant defense mech at a time, as well as the above |
| Any, on water | Destroyers, more often as alert rises and on ocean worlds (`spawn-kind`) |

- Range and speed scale smoothly with kaiju height so units remain readable threats before tapering off.
- **Destroyers** stay on water, cruise side-on once in range, and lob three-shell salvoes that bracket the target.
- **Giant mechs** stand `0.55×` the kaiju's height with `200` HP (a base claw does `12`). Every attack has a `1.1 s` telegraph: a twin-cannon salvo from range, or a stomp shockwave (radius `1.8×` its height) that jumping clears. Beating one fills the stomach and adds 6% height at once.
- Shells take ~0.7–1.2 s to arrive so moving players can dodge; impact damage falls off as $\sqrt{h_{\text{ref}} / h}$.
- Off-screen threats display directional arrows at the viewport edge.

### Ground Rivals (`(kaiju rival)`, `#26`)

- Appear starting at `25 m` (strays at `0.8–1.25×` player height), marked by a **purple edge arrow**.
- **Behavior:** Roam, slowly grow (`+0.1%/s`), and heal until approached (`< min(3.5 h, 1.75 R)`) or provoked by damage; walking far away breaks aggro.
- **Telegraphed moves:** Ground highlights red before every strike:
  - `claw`: `0.65 s` wind-up, `1.0 s` total — cleared by hopping (`lift ≥ 0.15 h`) or sidestepping.
  - `tail`: `0.8 s` wind-up, `1.35 s` total — cleared by hopping (`lift ≥ 0.15 h`).
  - `fire`: `1.0 s` wind-up, `2.3 s` total, `7.0 s` cooldown — cleared by jumping high (`lift ≥ 0.6 h`) or stepping out of the cone. The cone, its flames, and its warning all scale with the rival's breath length and width.
- **Breath elements:** Frost breath slows the player's walk by `20%` for `1.5 s`. Rivals with stronger breath, such as acid, bring down buildings faster.
- **Stray builds (`rival-build-for`):** Home a balanced fire breather, Ember a fire brute, Frost an armored frost flier, Moon a spring-legged plasma leaper, and Pelagia a gliding acid swimmer.
- **Defeat & devour:** Falling rival stays devourable for `90 s`. Walking over it restores `100` HP and multiplies height by `1.0 + 0.25 × clamp(h_r / h_p, 0.1, 1.5)` (next rival spawns `120 s` later).

### Planetary Rulers & the Prime Progenitor (`#104`)

- **Rulers:** The first rival on each planet is its named ruler, and it returns until it has been beaten once. Then strays take over. Each has its own build, size relative to the player, and toughness (divides damage taken). A nameplate shows while it fights.

| Planet | Ruler | Size | Toughness | Look |
| --- | --- | --- | --- | --- |
| Home | Gorrak, Tyrant of Home | `1.05×` | `1.2` | Horns, spines, bone club, fire |
| Ember | Cindermaw, Ember Warlord | `1.15×` | `1.4` | Armored quadruped, crushers, plasma |
| Frost | Hoarfang, Glacier Warden | `1.20×` | `1.4` | Carapace, scythes, twin fins, frost |
| Moon | Selene, Ridge Stalker | `0.90×` | `1.1` | Gaunt long-legged hopper, whip tail, acid |
| Pelagia | Thalassor, Tide Sovereign | `1.10×` | `1.3` | Frilled, finned, low-slung, acid |

- **Prime Progenitor trigger:** On Frost at **Stage 6 (`≥ 2,500 m`)**, until it has been devoured. Stage 6 was chosen over the 2,250 m escape height because it is an announced milestone and the one that unlocks *World Eater*. It replaces a roaming rival at once, and lets a fight or a meal finish first. It appears within `30 s` even if a rival was just beaten.
- **Phases** (`1.2×` size, toughness `2.0`), set by its health:
  1. Claw, tail, and frost breath at normal speed.
  2. **Enraged, below 50%:** moves play `1.35×` faster, rests drop from `0.7 s` to `0.4 s`, and it adds the `stomp`: a `1.0 s` wind-up at normal speed, then a shockwave `1.4 h` all around, cleared by hopping (`lift ≥ 0.15 h`).
  3. **Desperate, below 25%:** `1.6×` faster, `0.1 s` rests, and a stomp half the time.
- **Losing:** The player wakes still at Stage 6, and the Progenitor returns after `30 s` at full health. Its body never expires.
- **Victory:** Devouring it saves the game and opens the summary, with *Keep Roaming* and *New Game+*. New Game+ hatches at 8 m under a new seed and keeps the whole build recipe, even beyond the Stage 1 budget. Perks, mastery, quests, and the campaign record start over.

---

## Space Travel, Space Kaiju Encounters & 5-Body Solar System (`#28`, `#29`, `#30`, `#63`, `#65`)

### Space Flight Plane (`(kaiju space)`, `#28`)

Interplanetary trips remain playable from the tilted overhead camera on a flat 2D flight plane measured in **body heights at takeoff**:

- **Corridor:** `x ∈ [-12.0, 12.0]` lateral lane, `y ∈ [0.0, length]`, where `length` is `(route-trip-length from to)` in `(kaiju solar)`, from ~`101` (Home ↔ Moon) to ~`184` (Moon ↔ Frost); `130.0` is the default (`pull-in` draws the kaiju to center over the last `16` units).
- **Pacing:** Steady forward drift `1.8 / s` (`W`/`S` throttle ±40%, `Shift` boost `2×`). Unboosted trip at the default length takes ~60–90 s; boosted ~25–50 s.
- **Dodge:** `Space` dashes laterally (`9.0 / s` for `0.25 s`, `0.4 s` i-frames, `1.2 s` cooldown) and leaves fading afterimages.
- **Slipstream rings:** Seeded from the route, about one every `26` units. Flying through one multiplies speed by `1.7` for `2.5 s`, resets the dodge cooldown, and restores `5` health.
- **Speed lines:** Drawn while boosting or in a slipstream, except with reduced motion on.
- **Planetary rings:** Tilted ice rings around Frost and ash rings around Ember, fading in with `spaciness`.
- **Seeded asteroid belt:** Generated row by row (`row-gap = 2.5`), thickest at trip midpoint:
  - `pebble` (gold) — edible for growth (`0` damage).
  - `small` (brown) — breakable with claws, tail, or breath; `7` damage on collision.
  - `big` (gray) — indestructible hazard to dodge; `14` damage and `bump!` knockback.
- **Seamless swap:** Destination planet replaces departure planet at `y > 0.5 × length` while neither planet is visible.

### Space Kaiju Encounters (`(kaiju encounter)`, `#29`, `#63`)

Deterministic encounters occur **at most once per trip** via `(encounter-spawn-for-trip seed from-idx to-idx height)`, keeping quiet trips in the mix and scaling species odds with player height.

#### Ground-to-Space Ability Carryover

| Ground Ability | In Space |
| --- | --- |
| Claw combo (`F` / Left click) | Carries over — smashes small rocks and strikes nearby space kaiju |
| Tail spin | Carries over — 360° knockback / rock-clear sweep |
| Breath cone (`E` / Right click) | Carries over — burns small rocks and damages space kaiju |
| Jump (`Space`) | Replaced by lateral dodge dash with i-frames |
| Airborne slam & roof standing | Not applicable (no ground plane) |

#### Three Space-Dwelling Species

| Species | Body Radius (`size`) | Max HP | Max Speed (X / Y) | Signature Style |
| --- | --- | --- | --- | --- |
| `'void-stalker` | `1.1` | `80` | `5.2 / 3.1` | Agile ambush predator favoring fast `ram` lunges |
| `'nebula-leviathan` | `1.75` | `130` | `3.4 / 2.6` | Heavy cruiser favoring sweeping `breath` arcs |
| `'moon-wurm` | `3.2` (diameter `6.4`) | `200` | `2.1 / 2.2` | Colossal leviathan large enough to be mistaken for a moon; favors `hurl`ing asteroids and devastating rams |

#### Combat Rules, Recoil & Escape

- **Mood state machine:** `'approach` → `'stalk` → `'attack` → `'retreat` / `'dead`.
- **Telegraphed moves:** Every attack winds up cleanly (`0.55–1.05 s`) before triggering:
  - `(ram dx dy dmg)` — one-shot high-speed lunge along unit direction `(dx, dy)`.
  - `(breath dx dy range dmg)` — sweeping elemental cone across the active duration.
  - `(hurl vx vy radius)` — leads and launches an asteroid boulder along the flight plane.
- **Mutual recoil (`apply-recoil` / `encounter-recoil!`):** Collisions and heavy blows apply equal-and-opposite impulses along the contact axis, decaying smoothly with exponential drag.
- **Outrunning:** All three species cap forward pursuit (`2.2–3.1 / s`) above unboosted flight (`1.8–2.52 / s`) yet below boosted flight (`3.6–5.04 / s`). Boosting through the asteroid belt pulls past the escape gap (`12.0 + 1.5 × size`) and forces `'retreat`.
- **Defeat & devour reward (`encounter-reward`):** Reducing HP to `0` transitions to `'dead`. Devouring grants a capped height multiplier (`1.0 < mult ≤ 1.40`) and bonus meal (`≤ 0.10`), tapering gracefully at extreme player heights.

### 5-Body Solar System Plan (`#30`, `#65`)

Replacing the prototype's 3-planet loop (`Home → Ember → Frost → Home`), launch opens a **star-map destination picker** connecting five distinct worlds:

| Body | Theme | Radius | Gravity | Leave Height | Signature Regions, Ruler & Reward |
| --- | --- | --- | --- | --- | --- |
| **Cairn** | Moon | `1 km` | `5 m/s²` (`0.5 g`) | `62.5 m` (~63 m) | Low-G crater flats, research domes, safe first space trip practice; lunar ridge ruler & leap-assist parts |
| **Home** | Terra | `2 km` | `10 m/s²` (`1.0 g`) | `250 m` | Farmland, forest, coast, desert, polar cap, volcano, capital city; remembers player damage; looks tiny on Stage 5–6 return |
| **Pelagos** | Ocean World | `4 km` | `20 m/s²` (`2.0 g`) | `1,000 m` | Island archipelagos, naval fleets, deep trenches; aquatic ruler & amphibious/glide parts |
| **Ember** | Rival World | `4 km` | `20 m/s²` (`2.0 g`) | `1,000 m` | Volcanic basins overrun by roaming rival packs; warlord ruler & plasma/armor parts |
| **Frost** | Colossus Giant | `6 km` | `30 m/s²` (`3.0 g`) | `2,250 m` | Glacial continents, crystalline peaks, orbital seed beacon; Prime Progenitor endgame boss |

---

## Molt Perks, Skill Mastery, World Quests & Story Arc (`#20`, `#31`, `#69`)

Each system owns exactly one job so progression never collapses into redundant numbers:

- **Size (height & stage):** What can be eaten, enemy tiers, and which planets are escapable.
- **Modular parts:** Which abilities and elemental tools are equipped.
- **Molt perks:** At each stage molt, choose 1 of 3 build-defining perks (freely respeccable at nests).
- **Skill mastery:** Use-based progression across core actions (devouring, melee strikes, breath, flight/dodging, resilience).
- **Diegetic world quests (`#69`):**
  - *Rival Challenge* — topple an apex challenger marked across the globe.
  - *Dying Forest* — answer an ecological shift tied to destruction and regrowth.
  - *Orbital Signal* — trace a beacon linked to the origin of the planet-seeding eggs.
- **Story arc (`#31`):** The kaiju never speaks. Storytelling comes from world reactions and brief news/signal broadcasts that shift each planet's attitude (*feared*, *fought*, or *worshiped*). Stage 6 resolves the source of the eggs on Frost, unlocking a New Game+ egg carrying inherited parts.

---

## Saves & Creature Build Sharing Codes (`#21`, `#37`, `#67`)

### Atomic Versioned Save Format (`#37`, `#67`)

- **Location & slots:** Three slots stored under `$HOME` with autosave at nests, molts, and planetary landings.
- **Atomic writes:** Always write to a temporary file and rename into place so a crash never corrupts the prior save.
- **Schema & recovery:** Every file starts with an explicit format version number. Older versions migrate or fall back cleanly; damaged files report safely without crashing the cartridge.
- **Compact planet deltas:** Each planet stores only its `seed` plus a bounded delta log (destroyed landmarks/buildings, craters, defeated rivals, quest flags). Oldest small changes drop first if a size limit is hit. Away planets advance in one coarse catch-up step upon return rather than simulating off-screen.

### Creature Build Sharing Codes (`#21`, `#67`)

- Compact encoded text strings (recipe only, never meshes) storing format version, 4 body proportions, 6 part slots, and 3 paint colors.
- **Untrusted input rule:** Import parses strictly as data (never evaluated code) and clamps/validates every version tag, part ID, and slider bound against the active catalog.
- `$HOME/.kaiju-rivals.scm` holds up to 32 codes, one per line, that seed roaming planet rivals. The editor's `SAVE AS RIVAL` adds to it; invalid lines are ignored.

---

## Controls, HUD, Audio & Comfort Settings (`#33`, `#34`, `#36`, `#40`, `#73`)

### Controls

| Action | Ground | Space | Editor (`C` / `Tab`) |
| --- | --- | --- | --- |
| Move / Steer | `W` `A` `S` `D` (screen-relative) | `W` `A` `S` `D` (steer / throttle) | Mouse drag turntable |
| Run / Boost | `Shift` | `Shift` | — |
| Turn View | `Q` / `R` | Fixed forward | `Q` / `R` or drag |
| Jump / Dodge | `Space` (hold to charge) | `Space` (lateral dodge) | — |
| Primary Attack | Left click / `F` (3-hit combo, air slam) | Left click / `F` (smash / hit) | Live attack preview |
| Breath Attack | Right click / `E` | Right click / `E` | Live breath preview |
| Mute Audio | `M` | `M` | `M` |
| Debug Resize (prototype) | `-` / `=` or `[` / `]` | `-` / `=` or `[` / `]` | — |

Gamepad support follows the same action layout once added to Komodo in `exokomodo/summa`.

### HUD & Menus (`#34`)

- All widgets lay out dynamically from live `(km/width)` and `(km/height)` so small windows and fullscreen both work cleanly.
- Always visible: health, breath gauge, height/stage, current planet's height-to-leave target, and contextual alert/edge arrows.
- Pause menu includes a visual size comparison chart (house, tower, mountain, planet) and settings.

### Audio (`sounds/make_sounds.py`, `#36`, `#73`)

- Existing procedural WAV set: `step`, `eat`, `smash`, `land`, `jump`, `swing`, `shot`, `boom`, `fire`.
- **Size-to-pitch scaling:** `clamp((8.0 / height)^0.16, 0.45, 1.0)` with subtle per-call jitter (`±9%`) gives larger kaiju deeper, heavier voices.
- Rival roars and elemental breath layers (`frost`, `plasma`, `acid`) (`#73`).
- **Ambience (`#108`):** seamless `wind` and `space_amb` loops, blended by how far the camera has moved into space.

### Accessibility & Comfort Settings (`#40`, `#73`)

- **Motion & camera:** Screen-shake intensity slider, camera smoothing/sensitivity control, optional FOV comfort limit, and a toggle to prevent automatic camera turning.
- **Visual clarity:** Reduced flashing toggle for breath and explosions; no state signaled by color alone (edge markers pair red, purple, magenta, and gold with a chevron, horned diamond, four-point star, and ringed circle, each labeled).
- **Input & defaults:** Hold-vs-toggle options for sprint/breath, held by default; gentle defaults that players can dial up.

---

## Architecture, Performance Budgets & Testing Strategy (`#38`, `#39`)

### Library Layout

Pure R7RS Scheme libraries under `kaiju/lib/kaiju/` hold all rules so they run and test headless without a window; `kaiju/main.scm`, with the `kaiju/render/` and `kaiju/overlays/` files it includes, owns only input, rendering, audio triggers, and mutable frame glue.

| Library | Status | Responsibility |
| --- | --- | --- |
| `(kaiju sphere)` | Live | Planet radius/gravity, tangent frames, velocity-Verlet fall, stages, 30° camera projection |
| `(kaiju world)` | Live | Seeded hash, cube-sphere quadtree terrain, climate/towns, props, roof collision |
| `(kaiju attack)` | Live | Breath gauge state machine, claw/tail/flame hit volumes, jump charge, ray aim |
| `(kaiju army)` | Live | Stomach/digestion cap, alert scaling, tank/helicopter/jet/destroyer/mech AI, damage fade, defeat floor |
| `(kaiju rival)` | Live | Surface rival AI, telegraphed moves, size-scaled combat, defeat & devour reward |
| `(kaiju campaign)` | Live | Run record for the victory summary, saves, and New Game+ |
| `(kaiju space)` | Live | Flight plane steering/boost/dodge, seeded slipstream rings and asteroid belt, bumps, arrival |
| `(kaiju encounter)` | Live | Space kaiju species, deterministic per-trip spawning, telegraphed attacks, recoil, escape, rewards |
| `editor`, `map`, `progression`, `save` | Planned | Modular editor (`#55`), star-map & globe minimap (`#65`, `#71`), perks/quests (`#69`), atomic saves & share codes (`#67`) |

### Performance Budgets (`#38`)

- **Target:** 60 FPS (`16.6 ms` frame budget) in `-c opt` builds.
- **Terrain & visibility:** `split-budget = 12` newly allocated quadtree nodes per frame, horizon culling, shrinking/removing outgrown detail levels, and idling off-screen planets during spaceflight.
- **Entity caps:** Bounded active army units (`≤ 8` at max alert), one ground rival per planet, at most one active space encounter per trip, expiring flame/puff particle pools.
- **C offload rule:** Keep policy and rules in Scheme; move inner per-vertex / per-triangle loops into Komodo C calls if profiling shows Scheme exceeding frame budget.

### Testing Strategy & Runtime Hygiene (`#39`)

- **Runtime rules:** Pure R7RS libraries avoid `vector-map` and never pass negative bases to `expt` (ensuring deterministic portable execution in Komodo's Scheme runtime).
- **Automated Bazel suite (`bazel test //kaiju/...`):**
  - Library unit tests (`sphere_test`, `world_test`, `attack_test`, `army_test`, `rival_test`, `space_test`, `encounter_test`).
  - Cartridge-driven headless tests (`play_test`, `trip_test`) verifying eating, growth, combat, escape velocity across planet sizes, defeat recovery, and round trips.
  - Deterministic replay smoke test (`smoke_test`) running twice and asserting byte-identical PNG screenshots and DRON state dumps.
- **Core invariants:**
  - Full great-circle laps (equatorial, polar, diagonal) return to starting point and heading within tolerance.
  - Free-jump apex agrees with gravitational energy conservation and matches `height-to-leave = R² / (8 R₀)`.
  - Identical seeds produce identical terrain, asteroid belts, and space encounters.
  - Defeat never drops a stage; encounters are always outrunnable at boost speed; imported creature codes are validated before use.
