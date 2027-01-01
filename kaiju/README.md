# Kaiju (prototype)

A small prototype for the kaiju game that is being remade as described in [`DESIGN.md`](DESIGN.md). Walk around small round planets seen from behind the kaiju, eat and grow through nine stages, customize your kaiju, pick Molt Perks, explore landmarks on a globe minimap, and launch across a five-body solar system to confront cosmic rivals.

```bash
bazel run -c opt //kaiju
```

Pass `-- --seed 3` for a different solar system seed. The default build works too, but runs slower.

## Controls

| Key | Action |
| --- | --- |
| Mouse | Look around, from near the ground to almost overhead |
| `W` `A` `S` `D` | Walk the way the camera faces (or swim where you look, brake, and swim sideways in space) |
| `Shift` | Run on the ground, and up walls / stroke hard in space, from Pelagia on |
| `Q` / `R` | Turn the view (scaled by Comfort turn speed), or bank it in space |
| `Space` | Jump (tap for a hop, hold up to 1s for higher, even at a run; hold in midair to [glide](#moves-p); on a wall, jump off it; roll or kick off a rock in space) |
| `X` | Dodge on the ground, the way you steer. Once learned, dash in midair, once a jump, or charge along the ground with `Shift` held. On a wall, dash sideways along it with `A` or `D`, or else away from it. In space, dive to the spot on a world you look at |
| `Z` or middle click | [Lock on](#fighting) to an enemy, or stop. On a wall, `Z` lets go of it |
| Click or `F` | [Light attack](#fighting) where the camera points |
| Right click or `Y` | Heavy attack. In the air, slam down. In space, right click breathes |
| `1` – `5` | Change arms: claws, crushers, scythes, whip, twin pairs, as you learn them |
| `U` | Roar, once you have taken that from Home's ruler |
| `E` | Once learned, breathe fire/frost/plasma/acid where the camera points, while the gauge lasts. Let go to recharge |
| `T` | [Pick up](#picking-things-up) what is in front of you, devour a rival that is nearly beaten, or throw what you hold where the camera points, in space too |
| `H` | Wear the car you hold as fists, or ride the bus, tram, or train. At a run, ride the car too. Again to pull the fists apart, or pick the ride back up |
| `C` or `Tab` | Open the Kaiju Editor (shape, parts, paint, presets, build codes) |
| `P` | Open Moves and Molt Perks & Progression (moves, perks, skill mastery, world quests, planet affinity) |
| `N` | Open the Star Map to pick your next planetary destination |
| `G` | Toggle the orthographic globe minimap |
| `V` | Reopen the victory summary, once you have won |
| `K` | Open Comfort & Accessibility settings |
| `O` / `L` | Save / load the active slot (also autosaves on molts, landings, and mission checkpoints) |
| `Enter` | Start the [mission](#missions) whose ring you stand in |
| `J` | Switch between save slots 1, 2, and 3 |
| `Esc` | Pause: menu and scale comparison chart |
| `M` | Mute / unmute audio |
| `B` | At a manhole, below 6 m tall: climb into the [sewers](#being-hunted), or out again |
| `B` | Reset the [test yard](#test-yard-yard), while in it |
| `~` | Open / close the [console](../README.md#console). `(editor)` there opens the [dev menu](#dev-menu-editor) |

You hatch at 1.8 m in an alley of Home's capital, and can grow to 267,000 km. Sprinting covers 12 body heights a second at first and eases down to 1 by 250 m. Full jumps last 3 to 10 seconds unless they escape.

Walk into anything shorter than about three quarters of your height to eat it and grow. Taller things block you until you [break them](#breaking-buildings). Eating is digested over time, so growth has a top speed. Food is worth less as you outgrow it. The `MOLT` bar shows how much of this stage is done, with what you are still digesting in a paler color, and what your last bites gave. When it fills, you molt into the next of nine stages, which begin at 1.8, 6, 40, and 250 m, then 1.25, 12.5, 125, 1,250, and 12,500 km. Making trouble gets you [hunted](#being-hunted). Eating or staying out of trouble restores health. If you're beaten, you wake at the egg having lost some growth, but never a stage.

Once you reach 25 m, one rival kaiju roams the planet; a purple horned diamond at the screen edge points to it. It leaves you alone until you come close or hurt it. The ground lights up red where it is about to strike: jump over claws and tail or dodge through them, and step out of its fire. Each planet has its own rival with its own breath; frost slows you for a moment. Beat it and walk over it to devour it, which heals you and gives you about 2% of the stage. The next one turns up a couple of minutes later.

In a town, people walk the sidewalks and cars, vans, buses, and trams follow the streets, stopping at the lights. Being near you scares them, and more so once you have made trouble. They run, freeze, hide indoors, film you, or drive off, and the fright spreads from one to the next until it fades. Your claws tear people apart at any size, and landing from a jump crushes anyone underneath; once you reach about 2.3 m, stepping on people crushes and feeds you in place, and picking someone up with `T` lets you bite them in half in your jaws. Blood stains the street and walls, coats your claws, jaws, and feet, and trails off in bloody footprints. Vehicles too tall to eat block you until you claw or burn them down. The bigger you get, the more simply the crowd and its remains are drawn: people and body pieces one by one, then streams of dots and red smears, then moving lights and stains.

Jump on top of a building or rock to stand on it; walk off the edge to drop. Eaten trees, cars, and animals grow back after a minute, and buildings [after half an hour](#breaking-buildings).

### Being hunted

At first nobody knows about you. Once you make trouble, anyone who sees you may call the police, which takes them two and a half seconds. Eat them, grab them, or get out of sight before the call is through and nothing comes of it.

The panel under the `MOLT` bar shows what they know, by an icon, a word, and a color, and how high the alert is:

| Icon | Word | Meaning |
| --- | --- | --- |
| Shut eye | `UNSEEN` | Nobody is looking for you |
| Magnifying glass | `SEARCHED FOR` | They go to where you were last seen, which is marked on the ground, and search wider and wider around it |
| Open eye | `SEEN` | Somebody has you in sight, and they may shoot |

To get away, put something between you and them: a building, an alley, or the edge of a roof. After two seconds out of sight they lose you. Stay hidden and out of trouble, and the alert falls until they give up and drive home. In the capital there is a manhole in every alley, and more in the roads. `B` climbs down, up to 6 m tall. Nobody can see or hurt you in the sewers, which run under all roads and alleys, but you can only walk there, and only get out at a manhole. From 40 m you are too big to hide.

Who comes depends on your size and on how much trouble you made:

| Your height | From little trouble to a lot |
| --- | --- |
| Below 6 m | Police cars, then vans of armed police |
| 6 to 15 m | Also soldiers with rockets, armored cars, and tanks |
| 15 to 40 m | Armed police, soldiers, armored cars, tanks, and helicopters |
| From 40 m | Tanks, helicopters, and jets from 80 m, and destroyers wherever there's sea |
| From 250 m | Also a giant defense mech, which takes many hits to bring down |

Below 40 m, a lot of trouble also brings a special hunter about as tall as you. It climbs walls and crosses roofs to get at you, and its blows need it close by, so keep running or fight it.

They come from real places. The capital has five police stations and two army bases, Shore Barracks and Fort Halden, and units drive from there along the streets or fly. Wreck a station or base and it is out of action for five minutes: help has to come from the next one, more slowly and only half as much. It also tells everyone where you are.

Markers at the screen edge show where units are. Shells take about a second to land, so keep moving.

### Missions

A gold ring and beam mark where a mission starts, and so does an orange square on the minimap. Stand in it and press `Enter`. There is one mission at a time, and some open only once you are tall enough or have finished another. Two are in the capital so far: First Night, near the alley you hatch in, and The Empty Shell after it.

A mission is a few steps: get somewhere, eat, destroy, or beat something, protect a place, hold out, or get away. The panel at the top shows the step, how far along it is, and the time left. The beam moves to where it leads. You never say a word: the story comes over the radio, in the news, and from what people shout.

Each step is a checkpoint, and is saved. If you go down, run out of time, or lose what you protect, you are back at the last one within a few seconds, and you don't lose growth. Loading a save goes back to it too. Finishing a mission gives growth, once, and points to spend on [moves](#moves-p). `P` shows how many you have. `Esc` and `LEAVE MISSION` gives up on one, and so does leaving the planet. It starts over from its place.

To add one, add it to the list in [`lib/kaiju/mission.sld`](lib/kaiju/mission.sld), which describes the parts. `mission_walk_test` then plays it from start to end.

### Breaking buildings

Buildings break where you hit them, a window wide and a floor high at a time, and the holes stay. Walk in through one, or climb what is left. How hard you hit depends on your size: at 1.8 m a wall takes a few claws, and from about 30 m you can run through buildings up to twice your height. You run up taller ones. Trees and rocks still just get shorter with each hit.

Knock out enough of the bottom and the rest comes down, toward the side that lost its support. A tower breaks what it lands on, and hurts anyone underneath, you included.

Rubble lies where it falls. Stand on it, claw it down to size, or [pick it up](#picking-things-up). Sometimes a door or a flat slab comes out whole. There are at most 48 pieces around at a time, and the oldest go first.

The city rebuilds itself over about 30 minutes, but only where you aren't looking.

### Picking things up

`T` picks up anything up to one and a half times as long as you are tall: people, cars, lampposts, trees, rocks, rubble, tanks, and later ships and whole towers. A giant mech has to be weak first. If it's too big, you are told how tall to grow. You can run, jump, glide, and climb walls with it.

While you hold something, dots show the way it would fly and a ring where it would land. Look up to throw higher. `T` throws it. Light things go further, and a running start helps. The bigger and faster it is, the harder it hits.

What else it does depends on its shape:

- **Long things**, such as lampposts, trees, and towers: click to swing them as a club. The third swing and a heavy one go all the way around, and knock cars and people flying.
- **Cars and vans:** `H` tears one in two, a half on each fist. `T` throws both. Once you have learned to ride, `H` at a run flattens it into a board instead.
- **Buses, trams, and trains:** once you have learned to ride, `H` flattens one to ride like a board, faster than you can sprint. Taking hold of a wall puts it back in your hands.
- **Flat things**, such as doors and slabs: a shield, for as long as you hold them. It stops most of what comes from the front, except while you hit with it.
- **People and animals:** click to bite and eat them in your jaws, if you are big enough, or `T` again to throw them into a wall or down the street.
- **[Weak](#fighting) enemies:** click to eat them for health.
- **Anything else:** click to bash with it.

Everything you use wears out, as the bar under its name shows, and then breaks. Rivals and giant mechs throw things too. They hold them over their heads first, and a red ring shows where it will land. Get out of the way, take it on a shield, or catch it with `T`.

## Fighting

Light and heavy attacks chain into combos, as long as you don't pause between them. Light ones run through your arms' own string. A heavy one ends it, and what it does depends on how many light ones came first: a smash, a spin, or a launch that knocks enemies into the air.

`1` to `5` change your arms, even in the middle of a combo. All but the claws have to be [learned](#moves-p):

| Arms | Good for | Light attacks | Launch with | From |
| --- | --- | --- | --- | --- |
| Claws | Speed | Claw, claw, spin | Light, light, heavy | Stage 1 |
| Crushers | Tanks, ships, mechs, and rulers | Claw, claw, smash | Light, heavy | Stage 1 |
| Scythes | Groups: wide cuts and spins | Claw, claw, spin, spin | Light, light, heavy | Stage 2 |
| Whip | Reach: cracks at an enemy up to 2.6 body heights ahead | Claw, claw, claw, spin | Light, heavy | Stage 2 |
| Twin pairs | Long, fast strings | Four claws, spin | Light, light, heavy | Stage 3 |

- **In the air:** a launch takes you up along with whatever it hit. Light attacks up there hold both of you up for as many as five hits, a heavy one slams everyone back down, and breath from below keeps them floating. You can launch any enemy on the ground that is up to one and a half times your height.
- **Mixing it up:** slams, throws, and breath don't end a combo, and neither does a dodge. `HITS` counts everything that lands on an enemy without a break of two seconds. The longer it runs, the harder you hit, up to 30% more.
- **Dodge:** `X` rolls the way you steer, or hops back if you don't. It breaks off an attack, and nothing can hurt you for about a third of a second, while you are see-through. The dash in midair does the same.
- **Lock on:** `Z` or middle click keeps the camera and your attacks on the nearest enemy. Your throws go for it too. When it falls, the next one takes its place.
- **Warnings:** every enemy attack shows itself first, with red ground, or a glowing gun and a line to where it aims. No more than three enemies attack at once, and a rival counts as one of them.
- **Eating:** enemies that take more than one blow have a health bar. Once one is `WEAK`, pick it up with `T` and click to eat it for up to 30 health. `T` next to a weak rival devours it on the spot.

Rivals and rulers fight by the same rules. They follow up a claw with the combo of their own arms, a warning before each blow, and theirs can launch you too.

## Moving

Every move leads into the next. Gliding and dashing have to be [learned](#moves-p) first:

- **Sprint:** builds to full speed in just under a second, 22 m/s at 1.8 m. Stopping and turning take a moment too. At a run you vault anything up to about your own height, and knock down small trees, animals, and cars.
- **Jump:** charging and leaping keep your running speed, and so does letting go of the keys in midair. A press just before landing or just after leaving an edge still counts. Hold `Space` into a landing to charge the next jump.
- **Wall run:** sprint into a wall too tall to vault and you run up it, or along it if you come at an angle, for as long as you like. `W` goes toward the wall, which is up, and `S` goes down. Over the roof's edge you keep your speed. At a corner you carry on around it, and the camera comes with you.
- **Climb:** without `Shift` you cling to the wall and climb, and with no keys held you hang on. A walk doesn't start a climb, but jumping at a wall does.
- **Off a wall:** `Space` jumps away from it, and charges as on the ground. With `W` held you leap on up it instead. `X` dashes, `Z` lets go, and any attack slams down.
- **Glide:** hold `Space` while falling. It works from two body heights up; lower than that, `Space` charges the next jump. `Glide Wings` go about four times as far.
- **Dash:** 6 body heights in a quarter of a second without falling, and out of it at a sprint. On the ground, `X` [dodges](#fighting) instead.
- **Slam:** a heavy attack in midair dives, from any height.
- **Land:** no fall hurts. One from more than 12 body heights, or a slam, cracks the ground. Hold a direction as you land, or press one within half a second, to roll out into a run.

## Moves (`P`)

You hatch able to sprint, run up walls, jump, slam, claw, grab, throw, and eat. The other 25 moves are learned along the way: about every 45 minutes on Home, and at least two more in each later stage. `P` opens the list, and `Tab` switches between it and your perks. Pick a move with `W` `A` `S` `D` or a click, and press `Enter` or click again to learn it.

Points pay for them. The first missions give 10 and 15, a world quest or a vast horror 30, devouring a ruler 40, a rival or space kaiju 20, and a giant mech 15. Anything else in the army gives up to half a point, and less as you outgrow it. A few moves can't be bought: only a ruler has them, and you take them by devouring it, or its whole world. The line under your arms shows your points and the next move to save up for.

| Move | Stage | Price | How | What it opens |
| --- | --- | --- | --- | --- |
| Air Dash | 1 | 10 | `X` in midair, once a jump | Route: roofs across the wider streets |
| Glide | 1 | 15 | Hold `Space` while falling | Route: from a tower's top to the next district |
| Crushers | 1 | 16 | `2` to wear them | Enemy: tanks, which shrug off claws |
| Ride | 1 | 18 | `H` with a car at a run, or with a bus, tram, or train | Activity: racing through traffic on a flattened car |
| Breath | 2 | 18 | Hold `E` | Enemy: helicopters, and whatever else keeps out of reach |
| Scythes | 2 | 18 | `3` to wear them | Enemy: crowds of them, cut down in one sweep |
| Wall Dash | 2 | 18 | `X` on a wall, with `A` or `D` | Route: around a tower without coming down |
| Whip | 2 | 18 | `4` to wear it | Enemy: what keeps its distance |
| Longer Combos | 3 | 20 | Two more light attacks in every string | Enemy: rivals, held in place for longer |
| Twin Pairs | 3 | 25 | `5` to wear them | Enemy: other kaiju, blow for blow |
| Shoulder Charge | 3 | 22 | Dash into a building, or `X` at a sprint on the ground | Route: straight through a block, however tall |
| Launching Slam | 3 | 18 | Any slam | Enemy: whole columns, thrown off their tracks |
| Second Dash | 4 | 50, or eat Selene | `X` again in midair | Route: over a valley in one jump |
| Rebound | 4 | 75 | Hold `Space` through a slam | Route: leap after leap across the wilds |
| Tyrant's Roar | 4 | eat Gorrak | `U`, every 8 seconds | Enemy: barrages, which it blows away along with whoever fired |
| Wave Runner | 5 | 100 | Run on the sea | Route: the open water between islands |
| Riptide | 5 | eat Thalassor | Slam into the sea | Enemy: fleets, thrown out of the water |
| Firestorm | 6 | 110 | Hold `E`: it reaches further and wider | Enemy: rivals who breathe back |
| Eruption | 6 | eat Cindermaw | Any smash or launch on the ground | Enemy: packs, burned on every side |
| Cliff Runner | 7 | 120 | Run up any wall | Route: up the frozen giants before they shake you off |
| Deep Chill | 7 | eat Hoarfang | Hold `E`: any breath slows a rival | Enemy: the Prime Progenitor |
| Slip | 8 | 100 | Dash or dodge into what won't break | Route: through ridges that close in behind you |
| Slow Blink | 8 | 120 | Dodge a blow as it lands | Enemy: what its body sends, slowed for 3 seconds |
| Comet Dive | 9 | 100 | Roll into an asteroid | Route: straight through the thickest rocks |
| Gravity Jaws | 9 | 130 | Swim near rocks small enough to eat | Activity: grazing on rocks at full speed |

Second Dash and Slip build on Air Dash, and Firestorm and Deep Chill on Breath, so those have to come first when you buy them. A body hatched with other arms than claws, as in New Game+, already knows how to use them.
### Getting heavy

Moves work at every size, but from about 6 m they start to feel heavier. It takes longer to reach a sprint, stop, and turn, strides get longer, and shorter falls land hard.

- **Footsteps** shake the ground more and more. From about 40 m they also break walls next to your feet.
- **Dash:** shorter and slower for its size. Once you learn Shoulder Charge, it goes through buildings instead of up them. On the ground, sprint and press `X`; it needs a second's rest in between. Without `Shift`, `X` still dodges.
- **Slam:** rolls on as a shockwave, four body heights out from 40 m. It takes the tops off buildings and flattens the rest, which you can still eat.
- **Wall run:** first houses, then towers, then the mountains of bigger worlds.
- **Small things:** you step over anything below your knee, and thin masts snap when you walk into them, however tall.
- **Water:** you wade on the bottom, or swim with your head out where it is deeper. It slows a small kaiju to 60%, and a giant hardly at all.

## Rulers, the Prime Progenitor & New Game+

The first rival on each planet is its ruler, with its own build, size, and a nameplate while you fight: Gorrak (Home), Cindermaw (Ember), Hoarfang (Frost), Selene (Moon), and Thalassor (Pelagia). A ruler keeps coming back until you have beaten it and have its [move](#moves-p). After that, unnamed strays move in. Devouring a ruler gives 15% of the stage, finishing a world quest 8%, and reaching a landmark for the first time 2%.

Beat Hoarfang on Frost and the **Prime Progenitor** wakes, for a kaiju at Stage 7 (125 km), which anything big enough to get there is. Its health sets its phase:

1. Claw combos, launches, tail, and frost breath.
2. Below 50%, enraged: shorter warnings, and stomps that send a shockwave all around it. Jump over them.
3. Below 25%, desperate: shorter warnings still, and hardly a pause between attacks.

If it beats you, or you load a save, the fight starts over. Devour it to win. The victory summary shows your time, planets, worlds eaten, whether Home was one of them, quests, kills, height, and build code, and offers **Keep Roaming** or **New Game+**: a new 1.8 m hatchling in another solar system that keeps your build, parts, and paint, while moves, perks, mastery, and quests start over. The finished run stays saved until you save, molt, or land in the new one, so `L` returns to it.

## Pause Menu (`Esc`)

`Esc` pauses on the ground or in space, and `Esc` or `Enter` resumes. Click a button or press its key:

| Button | Key | In space |
| --- | --- | --- |
| Kaiju Editor | `C` | Yes |
| Star Map | `N` | Yes |
| Molt Perks | `P` | No |
| Comfort | `K` | Yes |
| Save / Load | `O` / `L` | No |
| Leave Mission | `Q` | No, and only during one |
| Reset Run | `R` twice | Yes |

Resetting hatches a new 1.8 m kaiju at home in the same solar system and clears growth, build, moves, perks, mastery, and quests. It doesn't touch your comfort settings, and your save file stays until you next save, molt, or land.

The scale comparison chart stands your kaiju next to the eight familiar sizes nearest its own, and the radius of the planet you're on. They run from a man to the Earth, Jupiter, and the way to Earth's moon. Bars are true to scale. The chart zooms out as you grow, and bars with stripes near the top are taller than the chart.

## Dev Menu (`(editor)`)

Type `(editor)` at the `~` console to try out any size, place, or fight. To start in the menu, run `bazel run -c opt //kaiju -- --eval "(editor)"`. The game pauses while the menu is open, and `Esc` closes it. `Pin` keeps its readouts on screen during play. Drag a slider, or type a number and press `Enter`.

Everything in it is also a command, listed by `(help)`. A bad argument gets a message with the valid ones.

| Tab | Commands |
| --- | --- |
| Start | `(start! 'skyline)` begins at a stage; `(snapshot! "name")` and `(restore! "name")`, with a box and buttons in the menu; `(mission! 'first-night)` starts any mission, `(skip-step!)` finishes the step under way, and `(finish-mission! 'first-night)` finishes one |
| Size | `(height! 900)` in meters |
| Place | `(go! 'ember)` for a planet, a part of the capital such as `'downtown` or `'long-dock`, a landmark such as `'magma-well`, or `'start`; `(town! 3)` for a town on this planet; `(yard!)` for the [test yard](#test-yard-yard) |
| Kaiju | `(god! #t)`, `(breath! #t)`, `(unlock! #t)`, `(learn! 'glide #t)` to grant a move or `#f` to remove it, `(points! 50)`, `(growth! 10)` from 1 to 100, `(load-dev!)` |
| World | `(drop! 'car)` puts something to pick up in front of you, `(crowd!)` drops a crowd in front of you, `(clear-blood!)` clears blood, stains, footprints, and body pieces, `(topple!)` brings down the nearest building over 10 m tall, `(rebuild!)` puts back all that is broken on this planet, `(freeze-enemies! #t)`, `(alert! 5)`, which also reports where you are, `(spawn! 'tank 50)`, `(spawn-distance! 50)` for the menu's spawn buttons, `(people! 150)` and `(vehicles! 60)` for the fewest kept around you in the capital (towns get a third), `(edible! 'home)` makes a world small enough to eat from space at any size |
| World, in space | `(horror! 'attention 2)` meets a [vast horror](#vast-horrors) in a phase from 1 to 3: `'passerby`, `'attention`, `'hush-reef`, `'moonlimb`, `'likeness`, or `'inner-room` |
| Time | `(pause! #t)` stays paused with the menu closed, `(step! 1)`, `(speed! 0.5)` from 0.1 to 8 |
| View | `(free-camera! #t)`, `(shapes! #t)`, `(hit-areas! #t)`, `(frame-time! #t)`, `(draw-count! #t)` |
| Tune | `(tune 'jump-full 10)`, `(load-tuning!)`, `(reset-tuning!)`, `(print-tuning)`. See [Tuning](#tuning-tune) |

With the free camera on and the menu open, drag the view to move the camera, right-drag to turn and tilt it, and scroll to zoom. It stays there when the menu closes.

While the menu is open or pinned, its readouts list the time played in each stage next to what the [pacing tool](#pacing) expects of a typical player. The estimate follows the `GROWTH` numbers in the Tune tab.

The first change marks the run, and `DEV RUN` shows in the bottom left corner. A marked run saves to `~/.kaiju-dev-save.scm` and never to your three slots, and hatching again keeps the mark. Loading one of your slots, or starting over with an old save's body, goes back to an unmarked run with everything switched off, and `(load-dev!)` returns to the marked one.

### Starts & Snapshots

`(starts)` lists the stages you can begin at: `street`, `rooftops`, `skyline`, `giant`, `pelagia`, `ember`, `frost`, `sleeper`, and `space`. Each starts a new run in the same solar system, just as tall as that stage begins, with a body, moves, perks, and skill mastery to match. To launch straight into one:

```bash
bazel run -c opt //kaiju -- --eval "(start! 'skyline)"
```

A snapshot keeps the exact moment: where you are and how you are moving, attacks under way, enemies and shells, what the hunters know, the mission step under way, a trip through space, and everything knocked down or eaten on the planet you are on. Only what you were locked on to, people and traffic, blood and body pieces, dust, debris, loose rubble, and marks on the ground are left out, and a tower on its way down has already landed, and what happens next still depends on luck. Using a name again replaces its snapshot, and `(snapshots)` lists them. They are kept in `~/.kaiju-snapshots.scm`, in the save format with an extra `moment` section. Taking one doesn't mark the run, but going back to one does.

To add a start, add it to [`lib/kaiju/starts.sld`](lib/kaiju/starts.sld). A new variable that a snapshot should keep goes in both [`lib/kaiju/moment.sld`](lib/kaiju/moment.sld) and `moment-table` in `main.scm`. To add an entry to the menu, add a `dev-entry` to the list in [`overlays/dev.scm`](overlays/dev.scm).

### Test Yard (`(yard!)`)

A flat place to repeat the same jump. It has walls, platforms with gaps, ledges, ramps, boxes, dummies to hit, and vehicles that drive back and forth. Everything is laid out in body heights and built to your kaiju's size when it opens, so it works the same at 1.8 m and at 10 km. `WALL 8x` is a wall 8 body heights tall, with its size in meters below. Changing size with `(height! 900)` builds it again to fit.

The readouts show your speed, the height and length of the last jump, its time in the air, how high it got up a wall beside it, and the damage done to dummies. A plain claw does 12, and a giant mech has 200.

`B` resets the yard and puts the kaiju back at the start, at the size it came in. Practice there doesn't raise skills, and no rival turns up on its own. Walls, ledges, ramps, and dummies can't be broken. Boxes and vehicles can be eaten once they are small enough. To leave, go to any other place, such as `(go! 'start)`. Snapshots can't be taken there.

### Tuning (`(tune)`)

The Tune tab has a slider for each number that sets how movement, weight, the camera, combat (including `blood-amount` and `blood-seconds`), and growth feel. A change applies at once, everywhere in the game, and marks the run. Lengths are in body heights. At the console, `(tune 'jump-full)` reads a number and `(tune 'jump-full 10)` sets it.

The `WEIGHT` sliders are for what changes with size. Each number has a value at 1.8, 6, 40, and 250 m, and sizes in between get something in between. `(tune 'dash-40 8)` makes the dash of a 40 m kaiju longer.

Changed numbers are kept in `~/.kaiju-tuning.scm`. The game never reads that file by itself: every start uses the numbers in the source until you press `LOAD KEPT`. `RESET ALL` goes back to the source's numbers and leaves the file alone, and so does loading one of your slots.

`PRINT` writes every number as Scheme to the terminal, and `(print-tuning)` writes it to the console. Paste it over `defaults` and `table` in [`lib/kaiju/tuning.sld`](lib/kaiju/tuning.sld) to make it the game's own. To add a number, add it to `defaults` and `plain-knobs` there, and read it with `(tuned 'name)`. For one that depends on height, add a row to `table` and `rows`, and read it with `(by-height 'name height)`.

## Kaiju Editor (`C` / `Tab`)

Press `C` or `Tab` on the ground to open the turntable editor (`Esc`, `C`, or `Tab` closes it, `Z` undoes). Shape your body proportions (`Bulk`, `Legs`, `Tail`, `Jaw`), equip stage-gated parts across six slots (`Head`, `Arms`, `Back`, `Tail`, `Breath`, `Legs`) within a complexity budget (6 at Stage 1, 9 at Stage 2, 12 at Stage 3, 15 at Stage 4+), paint hide/belly/plates, pick presets, randomize, and preview attacks live. Parts change how the kaiju plays, including `Glide Wings`, `Carapace` / `Armor Crest`, and alternate breath elements (`Frost`, `Plasma`, `Acid`). Arms cost nothing, since each is a [way to fight](#fighting) that you can switch to at any time. The Presets tab shows your shareable `KJ1-...` build code.

To use someone else's code, click `IMPORT CODE` in the Presets tab, type it, and press `Enter` (`Esc` leaves the box). Parts your stage can't carry yet are trimmed. `SAVE AS RIVAL` adds your current build to `~/.kaiju-rivals.scm`, which holds up to 32 codes, one per line, and drops the oldest when full. While it holds any valid codes, planet rivals are picked from it.

## Progression & Molt Perks (`P`)

- **Skill Mastery**: Using `Claws`, `Tail`, `Breath` (throttled to 1 use per 0.8s of active breathing), `Leap`, and `Feast` levels each skill up to Lv 8 (up to +50% bonus with diminishing returns).
- **Molt Perks (Stages 2–9)**: Each molt opens a perk slot without interrupting play. Press `P` to choose 1 of 3 deterministic perks (`1`/`2`/`3` or click a card), or press `R` to respec. `World Eater`, from Stage 6, also raises what you can swallow from 75% to 92% of your height, and your feet and jaws reach 25% further.
- **World Quests & Planet Affinity**: Four diegetic quests per planet (`Rival's Challenge`, `Ancient Monolith`, `Dying Forest`, `Orbital Signal`) advance through devouring rivals, waking landmark monuments, defeating space kaiju, and landing on new worlds. Completed quests shift each planet's affinity stance (`NEUTRAL`, `WORSHIPED`, `FEARED`, `FOUGHT`) and grant stacking bonuses.

## Globe Minimap, Biomes & Landmarks (`G`)

A lightweight orthographic globe minimap sits in the top-right corner during ground play (toggle with `G`). It caches sparse biome samples (`ocean`, `coast`, `plains`, `forest`, `highland`, `peak`, `ashfield`, `glacier`, and `crater` on the Moon), plots units, your rival, and 6 seeded landmarks from each planet's own catalog (clamping back-hemisphere landmarks and rivals to the rim), and displays your current biome and nearest landmark. It points the way to monuments, and to where missions start and lead.

A monument stands at each landmark: rune-carved monoliths and gates, towers and citadels, glowing craters and sunken basins, beacons, a cracked nest, town banners, and jagged crests. They are dull and dark until you walk up to one, or attack or breathe (`E`) from a little further off. Then it lights up for good with a chime and a spreading ring, and matching world quests advance. They never block your way.

## Solar System & Space Encounters (`N`)

Every world pulls at 10 m/s², so a full jump beats escape velocity once you're an eighth of its radius tall, carrying you to the destination selected on the Star Map (`N`, click a body, press `1`–`6` for those you can land on, or `Tab` to cycle). Each planet keeps its own terrain (dry cratered plains and research domes on the Moon, island archipelagos on Pelagia, calderas and basalt spires on Ember, snow ridges and crystals on Frost, and hair and skin on a world the map won't name):

| Body | Radius | Height needed to leave |
| --- | --- | --- |
| Moon | 4 km | 500 m |
| Home | 10 km | 1,250 m |
| Pelagia | 100 km | 12.5 km |
| Ember | 1,000 km | 125 km |
| Frost | 10,000 km | 1,250 km |
| Unnamed | 100,000 km | 12,500 km |

Past Home, everything on a world grows with it: trees, beasts, ruins, reefs, and armies are ten times as big on each world as on the last. The Star Map says how tall you have to be before the next one has anything small enough to eat. You always are by the time you can leave the one before it. When you land, a sprint around any of them takes about 8 minutes.

### Swimming Through Space

One open space holds every world, and you swim through it in any direction. Nothing is up out there: the mouse turns the view all the way around, and `Q` / `R` bank it. **Level Horizon in Space** in the Comfort menu keeps the horizon level instead.

- **Strokes:** hold `W` to swim where you look, `A` / `D` to swim sideways, and `S` to brake. Let go and you glide.
- **Rolls:** `Space` rolls aside, and nothing hits you for a moment. Next to a rock or a moon it kicks off instead, toward where you look.
- **Swings:** worlds and moons pull on you. Pass close by one and you come out faster than you went in.
- **Rocks:** eat the golden pebbles, smash the small ones, and keep clear of the big gray ones. `T` takes hold of a rock or a moon up to your own size and throws it where you look. Claws, tail, and breath work as on the ground, and an attack eats a small rock you hold.
- **Space kaiju:** the `Void Stalker`, `Nebula Leviathan`, and `Moon Wurm` roam between worlds. Beat one and swim into it to devour it, or outswim it with hard strokes, kicks, and swings. None of them follows you to a world.

The first trip is clumsy. Every stage from Pelagia on teaches a move: hard strokes with `Shift`, steering while you glide, surging ahead out of a roll with `W` held, and then plain speed. The first trip to a world takes two to five minutes, and later ones go faster as you grow.

To land, look at a world and press `X` once you are close. You dive to the marked spot, and `W` `A` `S` `D` still move it on the way down. Swimming into a world lands too, unless it is small enough to eat. A world that is too big for you holds you off and says when to come back.

### Eating Worlds

Once a world is less than three quarters as wide as you are tall, its marker says `SMALL ENOUGH TO EAT`. Home's moon comes first, at 10.7 km, and Home at 26.7 km. Ten more worlds and gas giants wait around the unnamed one. They have no ground to land on, and the Star Map shows how tall you must be.

1. **Crack the crust:** keep hitting it with claws and tail, or breathe on it.
2. **Tear it open:** press `T` to take hold, and hold `S` to pull. `Space` or `T` lets go.
3. **Swallow the core:** look at it and hold `W`.

This takes 2 to 5 minutes. Whatever lives there throws rocks at you and sends a space kaiju, and each hard hit shakes you off and sets you back a little. If you swim away, the world slowly closes up again.

A world gives a tenth of a stage, full health, and its ruler's [move](#moves-p) if you don't have it yet. It is gone for good from space, the Star Map, and your save, and only its debris stays. You can eat Home or spare it, and the victory summary remembers which. Eating Frost takes the Prime Progenitor with it, which wins the game.

### Vast Horrors

Six things live between the worlds. Three turn up once each on trips from Ember on: the Passerby at 12.5 km, the Attention at 125 km, and the Hush Reef at 1,250 km. All six come in the last stage, starting with those you haven't eaten.

| Horror | How to beat it |
| --- | --- |
| The Passerby | A long procession that swims past, far too large to notice you. Grown up, you tear it off from the tail, or cut it short with a thrown rock |
| The Attention | A hole that turns to look at you, also far too large at first. Outswim its gaze and hit it from behind |
| The Hush Reef | A reef of dead gods that wakes a piece at a time. Tear the pieces off and eat them before the rest come at you together |
| The Moonlimbed | Its limbs are moons in orbit. Knock one loose, then grab it and throw it at the middle |
| The Likeness | A swarm that takes your shape and gives back every blow. It is solid only when it strikes |
| The Inner Room | A place that closes around you. Tear the cords inside, then get out through an open mouth as it falls in |

A bar at the top shows its phase and what is left of it. Swim into one you have beaten to devour it, which is worth less the second time. You can leave any of them by swimming away, and none follows you to a world. The one exception is the Inner Room once it starts to fall in: it keeps falling, and the way out is a mouth.

## Comfort, Accessibility & Audio (`K`, `M`)

Press `K` to open Comfort & Accessibility settings (also accessible in space):
- **Shake Scale** (`0%–100%`) and **Flash Scale** (`0%–100%`)
- **Turn Speed** (`0.4x–2.0x`) for `Q`/`R` camera turning
- **Mouse Sensitivity** (`0.2x–3.0x`) and **Invert Look**
- **Field of View** (`45°–90°`, default `60°`) 
- **Camera Sway** (`0%–100%`): how much the camera bobs with your steps. Reduced Motion turns it off
- **Mute Audio** (synced with `M`)
- **SFX Subtitles** (diegetic captions like `[ROAR]`, `[SMASH]`, `[CRUNCH]`, `[TEAR]`, `[SPLAT]`, `[FROST BREATH]`, `[WHOOSH]`, `[ASTEROID]`)
- **Reduced Motion** (zeroes shake & flash and hides speed lines in space, while remembering your previous values)
- **Level Horizon in Space** (off by default: the view has no fixed up out there)
- **Toggle Sprint** and **Toggle Breath** (off by default: hold the key. On: press once to start and again to stop; breath also stops when the gauge runs out)

Slams, a rival's claws and tail, and beating a rival or space kaiju freeze the action for a few hundredths of a second. Shake Scale shortens that freeze, down to none at `0%`, and Flash Scale thins out flying debris and fades the marks that breath and slams leave on the ground.

Markers at the screen edge differ by shape and label as well as color: a chevron for the police and army, a horned diamond for the rival, a four-point star for space kaiju, and a ringed circle for your destination.

Audio includes element-matched breath sounds (`fire`, `frost`, `plasma`, `acid`), gore sounds (`crunch`, `tear`, `splat`), `roar` (rivals & space kaiju), `asteroid` (impacts & smashes), `chime` (waking a monument), and `whoosh` (rolls, swings, throws, slam start, and planet escape), alongside `step`, `eat`, `smash`, `land`, `jump`, `swing`, `shot`, and `boom`. Quiet looping beds play underneath: `wind` on the ground, blending into `space_amb` as you leave the planet.

## Save & Load (`O` / `L`)

Press `J` to switch between three save slots (shown in the bottom bar), `O` to save, and `L` to load. Slot 1 is `~/.kaiju-save.scm`; slots 2 and 3 are `~/.kaiju-save-2.scm` and `~/.kaiju-save-3.scm`. Writes are staged in a `.tmp` file for crash recovery. Reaching a new stage (a molt), landing on a planet, reaching a mission checkpoint, finishing a mission, eating a world, and winning autosave to the active slot.

A save holds your seed, planet, height, health, build, eaten-object log, skill mastery, Molt Perks, world quests, discovered landmarks, comfort settings, and campaign record (total time and time per stage, planets, quests, kills, fallen rulers, vast horrors met and eaten, victory, moves, and points), and what is broken in the cities of every planet. Loose rubble isn't kept, and past 4,096 damaged buildings the oldest damage is dropped. It also holds finished missions, the last checkpoint, and which worlds you have eaten. A damaged or out-of-range save is refused and leaves the current game untouched.

Saves from before there were moves to learn keep every move up to the stage they have reached.

Saves from versions 1 and 2 can't continue. Press `L` on one and the game says so, and pressing `L` again starts a new run with its body. The old file is kept until you press `O` to save over it. Until then nothing autosaves to that slot, and New Game+ asks you to save first.

## Pacing

```bash
bazel run //kaiju:pacing
```

This prints how many hours each stage takes and the total, next to the target, without opening a window. It plays through the stages with the game's own rules for food, digestion, rewards, perks, and quests, for three players: one who only follows the story, a typical one, and one who does everything.

How fast they eat, fight, travel, and finish missions is guesswork, and all of it sits in the `assumptions` table in [`lib/kaiju/pacing.sld`](lib/kaiju/pacing.sld). Correct it from the play times that the dev menu shows. `game-stages` in the same file lists what there is to do in each stage. There are only two missions yet, and defeats aren't counted.

To make a stage longer or shorter, change its row in [`lib/kaiju/stages.sld`](lib/kaiju/stages.sld). That table also holds where each stage begins, its target hours, and what big rewards give. `pacing_test` fails if a typical player takes less than 30 hours, or if a stage misses its target by more than a quarter.

## Code

- [`lib/kaiju/sphere.sld`](lib/kaiju/sphere.sld): height limits, planet radius and gravity, tangent frames, sprinting speed, and jumping and time in the air.
- [`lib/kaiju/moves.sld`](lib/kaiju/moves.sld): speeding up, turning, and stopping, when a jump counts, dashes, charges, footsteps, wading, hard landings, vaults, and how the body leans.
- [`lib/kaiju/walls.sld`](lib/kaiju/walls.sld): taking hold of walls, moving on them, rounding corners, going over the top, and jumping off.
- [`lib/kaiju/camera.sld`](lib/kaiju/camera.sld): the camera's angle and distance, keeping it out of walls and the ground, and how far the haze lets it see.
- [`lib/kaiju/view.sld`](lib/kaiju/view.sld): the shapes of the ground, buildings, and props, as triangles for meshes.
- [`lib/kaiju/city.sld`](lib/kaiju/city.sld): plans of the capital and smaller towns, with roads, blocks, buildings, and where the walls are, police stations and bases, sewers, and what can be seen from where.
- [`lib/kaiju/wreck.sld`](lib/kaiju/wreck.sld): what is broken of a building, what still holds, and which way it falls.
- [`lib/kaiju/rubble.sld`](lib/kaiju/rubble.sld): loose pieces, and what a falling tower hits and when.
- [`lib/kaiju/combat.sld`](lib/kaiju/combat.sld): fighting styles, combos, launches, whose turn it is to attack, and who can be eaten.
- [`lib/kaiju/grab.sld`](lib/kaiju/grab.sld): what can be picked up, how it flies when thrown, what it is good for, and how fast it wears out.
- [`lib/kaiju/crowd.sld`](lib/kaiju/crowd.sld): the people and traffic on a city plan, how fright spreads through them, and the way along the streets for those who hunt you.
- [`lib/kaiju/gore.sld`](lib/kaiju/gore.sld): blood spray, ground and wall stains, bloody claws, jaws, and footprints, claw-to-jaw bites, flying and lying body pieces, crowd-scale smears, and their capped pools.
- [`lib/kaiju/world.sld`](lib/kaiju/world.sld): seeded planet, terrain quadtree, towns, and standing objects.
- [`lib/kaiju/attack.sld`](lib/kaiju/attack.sld): fire/element gauge, flame cone, reach, jump strength, and aiming.
- [`lib/kaiju/stages.sld`](lib/kaiju/stages.sld): the nine stages, and every number that sets how long they take.
- [`lib/kaiju/growth.sld`](lib/kaiju/growth.sld): what food and big rewards are worth, and how fast food is digested.
- [`lib/kaiju/pacing.sld`](lib/kaiju/pacing.sld): how long the campaign takes, when each move is learned, and the assumptions behind that.
- [`lib/kaiju/army.sld`](lib/kaiju/army.sld): police, military units, and special hunters, which of them suit your size and deeds, how they move and attack, and damage.
- [`lib/kaiju/hunt.sld`](lib/kaiju/hunt.sld): being unseen, searched for, or seen, how far everyone can see, and which station or base sends help.
- [`lib/kaiju/mission.sld`](lib/kaiju/mission.sld): the missions, their steps, and when a step is finished or failed.
- [`lib/kaiju/rival.sld`](lib/kaiju/rival.sld): rival kaiju AI, planetary rulers, the Prime Progenitor's phases, telegraphed attacks, and damage.
- [`lib/kaiju/campaign.sld`](lib/kaiju/campaign.sld): what a run has done so far, for the victory summary, saves, and New Game+.
- [`lib/kaiju/space.sld`](lib/kaiju/space.sld): swimming through open space, the pull of worlds, rolls, kicks, asteroids, and moons.
- [`lib/kaiju/devour.sld`](lib/kaiju/devour.sld): the steps of eating a world, how it heals, and how it is defended.
- [`lib/kaiju/build.sld`](lib/kaiju/build.sld): body proportions, stage-gated parts, budgets, palettes, presets, and stats.
- [`lib/kaiju/save.sld`](lib/kaiju/save.sld): atomic save/load serialization, `KJ1-...` build sharing codes, and the local rival pool.
- [`lib/kaiju/solar.sld`](lib/kaiju/solar.sld): the six worlds you can land on and the ten you can only eat, orbital positions, where the worlds are in open space, planetary ring colors, and route helpers.
- [`lib/kaiju/encounter.sld`](lib/kaiju/encounter.sld): cosmic space kaiju encounters (`Void Stalker`, `Nebula Leviathan`, `Moon Wurm`).
- [`lib/kaiju/horror.sld`](lib/kaiju/horror.sld): the six vast horrors, when they come, and the rules of each fight.
- [`lib/kaiju/horror_body.sld`](lib/kaiju/horror_body.sld): the shapes their bodies are built from, and how they move.
- [`lib/kaiju/powers.sld`](lib/kaiju/powers.sld): the moves to learn, what each costs and opens, and what gives points. To add one, add a row to `moves`, and ask `(knows? 'name)` in `main.scm`.
- [`lib/kaiju/progression.sld`](lib/kaiju/progression.sld): skill mastery, Stage 2–9 Molt Perks, world quests, and planet affinity.
- [`lib/kaiju/map.sld`](lib/kaiju/map.sld): orthographic globe projection, biomes, seeded landmarks, and minimap markers.
- [`lib/kaiju/monument.sld`](lib/kaiju/monument.sld): landmark monument shapes, colors, sizing, horizon culling, and wake distance.
- [`lib/kaiju/comfort.sld`](lib/kaiju/comfort.sld): comfort/accessibility scales, toggles, hold-or-toggle input, and reduced motion.
- [`lib/kaiju/juice.sld`](lib/kaiju/juice.sld): hitstop length, and the capped pools of flying debris and ground decals.
- [`lib/kaiju/sizes.sld`](lib/kaiju/sizes.sld): familiar heights, from a man to Earth's moon, and the scale comparison chart's zoom.
- [`lib/kaiju/dev.sld`](lib/kaiju/dev.sld): what the dev menu's entries accept, and how their sliders scale.
- [`lib/kaiju/starts.sld`](lib/kaiju/starts.sld): the height, body, perks, and practice that each `(start!)` begins with.
- [`lib/kaiju/moment.sld`](lib/kaiju/moment.sld): what a snapshot holds beyond an ordinary save, and how it is checked.
- [`lib/kaiju/tuning.sld`](lib/kaiju/tuning.sld): the numbers tuned by feel, with their ranges, and the table of what changes with height.
- [`lib/kaiju/yard.sld`](lib/kaiju/yard.sld): the test yard's layout, vehicle paths, jump readouts, and damage count.
- [`lib/kaiju/ui_layout.sld`](lib/kaiju/ui_layout.sld): rects and number formats for the editor, star map, molt, and comfort overlays.
- [`lib/kaiju/pose.sld`](lib/kaiju/pose.sld): the kaiju's body parts for a pose and build, placed for drawing.
- [`lib/kaiju/math_util.sld`](lib/kaiju/math_util.sld): clamping, easing, number formatting, and projected-point helpers.
- [`pacing.scm`](pacing.scm): entry point of the pacing tool.
- [`main.scm`](main.scm): state, input, rules, audio hooks, and the frame loop. It includes the files below, which share its state.
- [`render/`](render/): drawing for the meshes, the scene, the kaiju and its enemies, space trips, missions, and the HUD and minimap.
- [`overlays/`](overlays/): input and drawing for the editor, star map, molt, comfort, victory, and pause screens, the dev menu, and the test yard.

The sounds come from [`sounds/make_sounds.py`](sounds/make_sounds.py).

Test with `bazel test //kaiju/...`.
