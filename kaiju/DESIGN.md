# Kaiju: Design Document

This document has two parts. [Part 1](#part-1-the-game-we-are-making) is the design set by [#208](https://github.com/exokomodo/arcade/issues/208), which replaced the direction in [#4](https://github.com/exokomodo/arcade/issues/4). [Part 2](#part-2-the-game-today) describes how the current code works. A note under each heading there names the ticket that replaces it, and that ticket updates the section. Sections without a note stay.

---

# Part 1: The Game We Are Making

## Concept, Tone & Core Pillars

You hatch in a city, the size of a man. You run up walls, leap between rooftops, and eat whatever is small enough. Over 30 hours or more you outgrow the street, the skyline, and the planet, then four more worlds that are each ten times wider than the last. By the end you swim through space, eat whole planets, and fight things larger than worlds.

**Elevator pitch:** *Prototype* and *The Incredible Hulk: Ultimate Destruction*, with a hero who never stops growing.

### Tone

It starts as a grounded thriller about a city under attack and ends as cosmic horror. The change is slow, and every stage adds to it. People, animals, soldiers, hunters, and rivals bleed and break where they die: feet and falling towers crush them in place, claws tear them into pieces, thrown bodies splatter against walls and streets, breath burns, freezes and shatters, melts, or bursts them, and whoever is eaten whole is held in a claw and bitten in the jaws. Nobody floats, shrinks, or vanishes.

### Core Pillars

Each pillar exists to rule features in or out.

1. **Moving is the fun.** Every move leads into the next. If crossing the city isn't fun with nothing else going on, nothing gets added until it is.
2. **You can always feel how big you are.** The moves stay and the things get bigger. Run, climb, leap, grab, throw, and eat work the same way on cars, towers, mountains, and moons.
3. **Every landing makes you small again.** Each world is ten times wider than the last and has trees, beasts, and ruins to match.
4. **The monster is yours.** The body editor stays, and its parts become powers.
5. **It gets stranger the whole way.** Look, sound, people, time, and the HUD all drift together, from nothing in the first stage to almost nothing familiar in the last.

### Touchstones

| Game | What we take |
| --- | --- |
| *Prototype* | Wall running, gliding, being hunted across the rooftops |
| *The Incredible Hulk: Ultimate Destruction* | Charged jumps, throwing anything, turning cars into weapons |
| *Ratchet & Clank*'s Giant Clank levels | Round planets you can walk all the way around |
| *Spore* | The creature editor and shareable build codes |

### Session Shape & Scope

- **Length:** 31 hours for a typical player, and never less than 30 (`bazel run //kaiju:pacing` estimates it).
- **First 15 minutes:** hatch, eat, run up a wall, cross the rooftops, and escape the police, with no page of instructions.
- **A sitting:** something new about every 45 minutes on Home, and a mission or activity that fits in a few minutes whenever you want one.
- **Build order:** one good hour at human size, then all of Home, then leaving it, then the rest. Play each step before starting the next.
- **Out of scope:** taking the shape of people you have eaten, multiplayer, mobile, and gamepad support, which Komodo doesn't have yet.

### Names to Choose From

"Kaiju" is a placeholder. These are suggestions for the owner. None has been checked for trademarks or existing games.

| Name | Why |
| --- | --- |
| **Outgrown** | What happens to every place in the game |
| **Hatchling** | Plain at the start, and grim once you know what the eggs are for |
| **Smaller Worlds** | What you leave behind, and what you eat |
| **Three Quarters** | The one rule for food |
| **Molt** | Short, and each stage begins with one |
| **What Laid You** | Puts the mystery in the title, at the cost of hinting at the ending |

---

## Movement Study

*Prototype* (2009) and *Ultimate Destruction* (2005) came from the same studio, Radical Entertainment, and share most of their moves. This page is built from guides and reviews, not from playing them side by side.

| Move | *Prototype* | *Ultimate Destruction* | Kaiju |
| --- | --- | --- | --- |
| Sprint | Never tires, [hops cars and barriers without losing momentum](https://en.wikipedia.org/wiki/Prototype_(video_game)). Speed is upgraded | Run button, with bought dashing attacks | Keep. 22 m/s in about a second. It vaults or shoves aside small things |
| Wall run | Scales any wall he touches | [Starts at a full run](https://www.nintendolife.com/reviews/2010/02/incredible_hulk_ultimate_destruction_retro). Without one he climbs | Take Hulk's rule: sprint to run up, otherwise cling and climb. No stamina limit |
| Charged jump | Yes, with four upgrades | [Yes, even while moving](https://www.nintendolife.com/reviews/2010/02/incredible_hulk_ultimate_destruction_retro) | Keep from the start. A full charge reaches 8 body heights and keeps running speed |
| Jump from a wall | Yes. Hopping during a wall run [adds speed](https://www.gamepressure.com/prototype/movement-p-1/z41e86) | [Yes](https://www.ludo.guide/guide/the-incredible-hulk-ultimate-destruction/the-incredible-hulk-ultimate-destruction-part-2), also off vehicles | Keep, and let it charge on the wall |
| Air dash | [Bought. Two per jump at most](https://www.alteredgamer.com/prototype/39802-powers-movement-and-survivability-guide/) | [Bought](https://www.gamerstemple.com/vg/games14/001615/001615g434.asp), and doubles as a dodge | One per jump, learned early |
| Glide | Bought | None in the guides, apart from hanging from a balloon | Keep. Wings from the editor glide further |
| Slam | Bought air attacks that hit harder from higher up | Bought air attacks | From the start |
| Falling | Never hurts, and [a long fall sends out a shockwave](https://en.wikipedia.org/wiki/Prototype_(video_game)) | Not confirmed | Never hurts. It cracks the ground and can be rolled out of |
| Vehicles as gear | Throws cars and drives tanks | Throws them, or rides a flattened one [like a board](https://www.gamerstemple.com/vg/games14/001615/001615g434.asp) | Take Hulk's: fists, shields, and a bus to ride, at every size |

### How the Moves Chain

- **Prototype:** sprint into a wall, run up it, jump off, dash, glide, dash again, land in a sprint. Height is the currency, and the air moves spend it.
- **Ultimate Destruction:** charge while running, leap, land, and leap again. The next jump is charging while the last one lands, so speed never drops.
- **Kaiju** joins the two. Any of these can lead into any other listed after it:

| From | Leads into |
| --- | --- |
| Sprint | Charged jump, wall run, vault, grab |
| Charged jump | Air dash, glide, slam, wall run |
| Wall run | Jump off, charged jump, sideways dash, over the roof's edge with speed kept |
| Air dash | Glide, slam, wall run |
| Glide | Air dash if unused, slam, wall run, landing |
| Slam or long fall | Roll into a sprint, charged jump |

The moves on the ground and in the air are built ([#217](https://github.com/exokomodo/arcade/issues/217)): sprint, vault, charged jump, air dash, slam, and roll. Their rules are in `lib/kaiju/moves.sld` and their numbers in the tuning panel. So are wall runs, climbing, and gliding for every body ([#221](https://github.com/exokomodo/arcade/issues/221)), with the rules for walls in `lib/kaiju/walls.sld`. Anything that can list its faces can be climbed, which is how cliffs and larger creatures will join in. Grabbing, carrying, and throwing are built too ([#222](https://github.com/exokomodo/arcade/issues/222)), with their rules in `lib/kaiju/grab.sld`. Combos, launches, dodges, and arms that change in a fight are built ([#224](https://github.com/exokomodo/arcade/issues/224)), with their rules in `lib/kaiju/combat.sld`. Being hunted and hiding are built ([#225](https://github.com/exokomodo/arcade/issues/225)), with their rules in `lib/kaiju/hunt.sld`. Everything past the basic moves is learned, with points or from a ruler ([#227](https://github.com/exokomodo/arcade/issues/227)): `lib/kaiju/powers.sld` lists each move with its stage, its price, and what it opens.

Weight is built as well ([#223](https://github.com/exokomodo/arcade/issues/223)). One table in `lib/kaiju/tuning.sld` has a number for each of 1.8, 6, 40, and 250 m, for sprinting, speeding up, stopping, turning, strides, steps, dashes, charges, landings, footsteps, shockwaves, wading, and camera sway. Past 250 m nothing in it changes, so a giant of 12.5 km moves like one of 250 m, in body heights. `weight_test` runs the same course at five sizes to check that.

### What to Change

- **The camera lost the player.** Reviews of [*Prototype*](http://www.gamingexcellence.com/pc/games/prototype/review) and [*Ultimate Destruction*](https://www.nintendoworldreport.com/review/4396) both say so, during air dashes and in tight spaces. Ours pulls back with speed and never ends up inside a wall ([#214](https://github.com/exokomodo/arcade/issues/214)).
- **Control suffered at speed.** The same two reviews found the heroes hard to control at times. Early and late jumps still count, and turning and stopping have weight without feeling slow ([#217](https://github.com/exokomodo/arcade/issues/217)).
- **Walls should be a choice.** Only a sprint into a tall wall starts a wall run. Low walls are stepped onto, vaulted, or smashed ([#221](https://github.com/exokomodo/arcade/issues/221)).
- **Good movement was sold back to the player.** *Prototype* charges for faster sprints and higher jumps. Here every basic move is there from the start, and what you earn is new moves.
- **Neither hero grows.** Every move needs a form for each size, and growing never takes one away ([#223](https://github.com/exokomodo/arcade/issues/223)).

---

## Camera

The camera sits behind and above the kaiju and turns with the mouse, from near the ground to almost overhead. Movement follows its direction. It pulls back with speed and size, and never goes through a wall or the ground. In space no direction is fixed as up, though a Comfort setting keeps the horizon level.

The world is drawn with depth through Komodo's 3D meshes (exokomodo/summa#443) and the HUD stays 2D on top. [#214](https://github.com/exokomodo/arcade/issues/214) built this on the ground. [#233](https://github.com/exokomodo/arcade/issues/233) did the same in space, where the camera has no fixed up. A Comfort setting keeps the horizon level.

---

## Sizes, Worlds & Time

### Stages

| Stage | Where | Radius | Height | Hours |
| --- | --- | --- | --- | --- |
| Street | Home | 10 km | 1.8 to 6 m | 3 |
| Rooftops | Home | | 6 to 40 m | 3.5 |
| Skyline | Home | | 40 to 250 m | 3 |
| Giant | Home | | 250 m to 1.25 km | 2.5 |
| Pelagia | Ocean world | 100 km | 1.25 to 12.5 km | 4.5 |
| Ember | Burning world | 1,000 km | 12.5 to 125 km | 4.5 |
| Frost | Frozen world | 10,000 km | 125 to 1,250 km | 4 |
| The Sleeper | Living world | 100,000 km | 1,250 to 12,500 km | 3 |
| Open space | Between worlds | | 12,500 to 267,000 km | 3 |

That comes to 31 hours. At the end you are about 21 Earths tall.

### Growth

- Height doubles about once every 40 to 105 minutes, 27 times in all. There is no way to rush it: food is worth less as you outgrow it, digestion has a top speed, and missions, rulers, and first discoveries give fixed shares ([#226](https://github.com/exokomodo/arcade/issues/226)).
- Each new stage is a molt that you see and feel. Losing never drops a stage.
- Eating heals. There is no hunger meter.

### One Rule for Food

**Anything shorter than three quarters of your height is food.** In the end that includes planets, which are measured by their diameter.

The rule sets small milestones too. At 1.8 m you can eat anything up to 1.35 m tall. A 1.7 m person becomes food at about 2.3 m, a two-story house of 8 m at 10.7 m, and the capital's tallest tower, at 250 m, at 333 m.

Grabbing has its own rule: anything up to about 1.5 body heights long can be picked up, thrown, or swung ([#222](https://github.com/exokomodo/arcade/issues/222)). A person can be thrown from the first minute, and a 4.5 m car at 3 m. Crowds are adults only.

### Speed, Jumps & Leaving a World

- **Gravity** is 10 m/s² on every world's surface.
- **Sprinting** covers about 12 body heights a second at 1.8 m (22 m/s), easing down to about 1 at 250 m, and stays there.
- **A full jump** reaches about 8 body heights, and lasts 3 to 10 seconds unless it escapes.
- **You can jump off a world once you are an eighth of its radius tall.** A full jump launches at `sqrt(2 × g × 8h)` and escape takes `sqrt(2 × g × R)`, so `h = R / 8`.

| World | Radius | Can be left at | Can be eaten at | Which happens during |
| --- | --- | --- | --- | --- |
| Home's moon | 4 km | 500 m | 10.7 km | Pelagia |
| Home | 10 km | 1.25 km | 26.7 km | Ember |
| Pelagia | 100 km | 12.5 km | 267 km | Frost |
| Ember | 1,000 km | 125 km | 2,667 km | The Sleeper |
| Frost | 10,000 km | 1,250 km | 26,667 km | Open space |
| The Sleeper | 100,000 km | 12,500 km | 266,667 km | The final fight |

Ten more worlds around the Sleeper have nothing to stand on and are there to be eaten. Each is small enough by the time the ones before it are gone, so they lead from the start of the last stage to the Sleeper even for a kaiju that spares Frost.

| World | Radius | Can be eaten at |
| --- | --- | --- |
| Tallow | 4,600 km | 12,267 km |
| Grist | 6,000 km | 16,000 km |
| Vesper | 8,000 km | 21,333 km |
| Marrow | 11,000 km | 29,333 km |
| Lantern, a gas giant | 15,500 km | 41,333 km |
| Hollow, a gas giant | 21,000 km | 56,000 km |
| Augur, a ringed giant | 29,000 km | 77,333 km |
| Threnody, a gas giant | 39,000 km | 104,000 km |
| Old Glut, a gas giant | 54,000 km | 144,000 km |
| Pale King, a ringed giant | 73,000 km | 194,667 km |

[#211](https://github.com/exokomodo/arcade/issues/211) sets the rules in code and resizes Home and its moon. [#232](https://github.com/exokomodo/arcade/issues/232) built the larger worlds, and [#234](https://github.com/exokomodo/arcade/issues/234) made them edible and added the ten beyond.

---

## Stages

### 1. Street (1.8 to 6 m, 3 hours)

**What you are.** An animal the size of a man, loose in a city of 2.5 km. Nobody knows what you are, and on a dark street you could be taken for a person. The alley is your home ground and the roofs are your escape.

**What you eat.** Bins, crates, bicycles, and strays, then people from about 2.3 m. Cars and vans follow as you near the end. Anything you can't eat yet, you can throw.

**What hunts you.** Witnesses, then police, then armed response. They know where you were last seen and search from there. Break their line of sight and the search dies down. The stage's boss is a special hunter your own size, who can follow you up walls.

**What is new.** Sprint, wall run, charged jump, slam, claws, grab, throw, and eat are there from the start. Air dash, glide, crushers, and riding cars come first after that.

**How strange it is.** Not at all. The news has explanations: an escaped animal, a gas leak, a man in a costume. They are all wrong in ordinary ways. Two things are off and nobody mentions them. Dogs tied up outside shops all face the same part of the sky. The foundations of the building where you hatched were poured around your egg, so it was there first.

### 2. Rooftops (6 to 40 m, 3.5 hours)

**What you are.** As big as a house, then as big as an apartment block. You still cross the city by its roofs, but now some of them give way. By the end the street is too narrow to hide in.

**What you eat.** Trucks, buses, kiosks, and houses, then small apartment blocks. Trams and lampposts are weapons first.

**What hunts you.** Soldiers with rockets, armored cars, tanks, and helicopters. Raiding a base weakens the response in its district for a while. The boss is a rival that hatched in the same city, from an egg like yours.

**What is new.** Breath, scythes, wall dash, and the whip. Weight arrives from about 6 m: longer strides, slower turns, heavier landings. Cutting out the bottom of a tower brings it down on whatever stands beside it.

**How strange it is.** The rival is the first sign that you weren't an accident. When it falls, every dog in the city barks once. The radio reads traffic news for streets that don't exist, and nobody corrects it. The stage ends when you are too big to hide.

### 3. Skyline (40 to 250 m, 3 hours)

**What you are.** Something the city can see from every window. Your footsteps break things. You climb towers instead of running through alleys, and by the end you look over the tallest of them.

**What you eat.** Office blocks, trains, ships in the harbor, and tanks. People are streams of dots, and then moving lights.

**What hunts you.** The army uses everything it has: tank columns, helicopters, jets, and destroyers off the coast. The city empties as you go.

**What is new.** Longer combos. The dash becomes a shoulder charge through a block, and the slam a shockwave across a district. The street where you hatched is now one step long.

**How strange it is.** The first openly strange event comes near the end. You roar, and something in the sky answers. The broadcasts call it an echo. After that some of the people who should be running stand still and look up.

### 4. Giant (250 m to 1.25 km, 2.5 hours)

**What you are.** A landmark. The horizon curves away below you and Home starts to feel like a ball. The fight has moved to other towns and the wilds.

**What you eat.** The tallest towers from 333 m, then whole towns, hills, and rivals.

**What hunts you.** The army's largest weapons and giant defense mechs, then Gorrak, Tyrant of Home, who is the last fight here.

**What is new.** Mountains are for running up. The last mission is the full jump at 1.25 km, straight into a first clumsy swim through space.

**How strange it is.** The answer in the sky comes back without being called. Soldiers lay down their weapons before you reach them. The days have begun to pass a little faster, and only the HUD's clock shows it.

### 5. Pelagia (1.25 to 12.5 km, 4.5 hours)

**What you are.** Small again. You land in the shallows of an ocean world with waves over your head, wade, swim, and dive into its trenches.

**What you eat.** Sea beasts, reefs, and floating cities. At 10.7 km, on the way out, Home's moon is the first world you eat.

**What hunts you.** Fleets, creatures of the deep, and Thalassor, Tide Sovereign, who fights at the surface and in the dark below it.

**What is new.** Swimming and diving, and at least two moves that suit this size. Eating a world is a fight in three steps: crack the crust, tear it open, and swallow the core.

**How strange it is.** Some islands are the backs of living things. Something as large as a continent turns over once and is never explained here. The tide follows you. People in the floating cities have a word for what you are, and it is older than their cities.

### 6. Ember (12.5 to 125 km, 4.5 hours)

**What you are.** One of many. This world belongs to other kaiju, and you arrive as the smallest among them.

**What you eat.** Rivals, volcanoes, and lava-fed forests. From 26.7 km you are big enough to go back and eat Home. The game never says you should.

**What hunts you.** Packs that hold ground and hunt each other as well as you. They can be led or eaten. Cindermaw, Ember Warlord, fights alongside its pack.

**What is new.** Leading a pack, running up mountains of this world's size, and swimming space well enough to go back.

**How strange it is.** Worshipers build cities on your trail, and their requests are missions. Cities rise and fall while you cross a plain. The angles of their temples stop adding up. The first of the vast horrors is seen from the ground, far too large to fight.

### 7. Frost (125 to 1,250 km, 4 hours)

**What you are.** The latest to arrive. Others like you came here and died standing. They are frozen in the middle of a step, large enough to be mountain ranges, and all of them were walking the same way.

**What you eat.** Glaciers, the beasts that live on the dead, and the dead themselves. From 267 km you are big enough for Pelagia.

**What hunts you.** Hoarfang, Glacier Warden, guards the way in. The Prime Progenitor is the last fight. It no longer ends the game.

**What is new.** Climbing and exploring the bodies, at least two moves that suit this size, and the reason for the eggs.

**How strange it is.** A path back may not lead where it came from. Distances are wrong and the map admits it. Nobody worships you here, and the few voices left on the radio are describing you from the inside.

### 8. The Sleeper (1,250 to 12,500 km, 3 hours)

**What you are.** A germ. The fifth world looks like a planet and isn't one. It is the last ground you ever walk on.

**What you eat.** Plains of skin, forests of hair, and seas that think. From 2,667 km you are big enough for Ember.

**What hunts you.** No army. Its body fights you as an infection, and it knows how you have been playing: lean on breath and what comes next doesn't burn.

**What is new.** The land changes behind you. Landmarks move, and the map lies in ways you can learn. The lids are closed when you land.

**How strange it is.** Nothing here is a place in the usual sense. The names on the HUD are its names for things. Health and goals stay readable. It ends when you are large enough to leave, and it wakes.

### 9. Open Space (12,500 to 267,000 km, 3 hours)

**What you are.** About as tall as Earth is wide, and growing. There is nothing left to stand on, so you swim, and moving is as good here as it was on the rooftops.

**What you eat.** Moons, planets, and gas giants. Frost at 26,667 km. Then the horrors, including those that once were too large to fight.

**What hunts you.** At least six vast horrors, some of which are places before they are enemies, and the Sleeper. It is awake and crosses the system the whole time. You can meet it early and flee.

**What is new.** Worlds are what you throw. At 266,667 km the Sleeper is small enough to eat.

**How strange it is.** This is the far end. Days are too short to see. No one notices you anymore, because nobody is left, or because they have lived on you for so long that they think you are the ground.

---

## Story

The kaiju never speaks, and nobody explains it to its face. The story comes through radio, news, what people shout, and what stands around on each world.

### The Truth

The fifth world keeps the working name **the Sleeper**. It says what the thing looks like and leaves the threat unsaid. The star map marks it as an unnamed world until the Prime Progenitor falls on Frost, so the name arrives together with its meaning.

The Sleeper lays eggs and sends them into young worlds. Each hatchling eats, grows, outgrows its world, and moves to a larger one. Everything it eats becomes part of one body, and that body is always drawn outward to the Sleeper. The eggs are how it feeds without waking. You are a mouthful that gathers itself.

No hatchling has arrived in a long time, because one refused. The Prime Progenitor worked out where it was going, stopped on Frost, and killed every sibling that came after it. The frozen giants are the ones it stopped. It wasn't guarding a treasure. It was starving the thing beyond.

### How It Is Told

| Stage | What the player learns |
| --- | --- |
| Street | The city tries to explain you and gets it wrong. Your egg was there before the city |
| Rooftops | There was a second egg |
| Skyline | Something hears you |
| Giant | You were always going to leave |
| Pelagia | Others came through here before you, and people remember them |
| Ember | Most who hatch stop here and rule something. You could too |
| Frost | All the dead were walking toward the same point in the sky, the one the dogs faced. The last fight is against the only one who tried to stop this |
| The Sleeper | What laid you. Growing on it is what it wants, until you are too big to swallow |
| Open space | It is awake and hungry, and for the first time something it laid might eat it |

### Endings

The last fight always ends with the Sleeper eaten. What follows depends on what you ate and what you spared, and Home counts above everything else. [#241](https://github.com/exokomodo/arcade/issues/241) builds these.

- **Home spared.** You curl up around it. The last broadcast comes from the city where you hatched, reading an ordinary weather report under a sky that is entirely you.
- **Home eaten, another world spared.** You drift beside the world you left alone. Its people look up and give you a name. It is the name that the people of Pelagia used for the Sleeper.
- **Nothing spared.** There is nothing left to eat and nothing to hear you. You close your eyes. Dust settles into plains and water gathers into seas. From far away you look like a planet.

In every ending an egg leaves you. New Game+ is what hatches from it: 1.8 m tall, with the body you built. You can also stay and roam what is left.

### Still Open

- **Going back early.** You are big enough to eat Home at 26.7 km, but a jump only leaves Ember at 125 km. Pelagia has the same gap on Frost, and Ember on the Sleeper. Either the trip back waits until you leave, or a mission offers an earlier way off. [#238](https://github.com/exokomodo/arcade/issues/238) meets this first.
- **Selene**, who rules the moon today, has no place in the new campaign yet. One option is to have her defend it while you eat it, on the way out of Pelagia.

---

# Part 2: The Game Today

The current game runs from 1.8 m to 267,000 km through the nine stages above, and is seen from behind the kaiju, on the ground and in space. The six bodies you can land on are the Moon (4 km), Home (10 km), Pelagia (100 km), Ember (1,000 km), Frost (10,000 km), and the Sleeper (100,000 km). Sprinting speed comes from the table by height in `(kaiju tuning)`, and walking is 0.4 times that. The [README](README.md) has its controls and rules.

## Rendering

### Meshes (`#214`)

The world is drawn with Komodo's 3D meshes, with depth. The HUD, the edge markers, and the menus are 2D and always on top. Everything is placed relative to the camera, which keeps positions exact on kilometer-scale worlds.

1. The planet is a quadtree of ground chunks. Each chunk in view has a mesh of its own for the ground. Buildings, trees, and rocks are copies of shared meshes. A chunk is built once and kept until it is far away or something on it changes.
2. At most two chunks are built per frame. Things grow in with distance and age, so nothing pops into view.
3. Haze matches the sky color and is complete just past the horizon, where the tallest things drop out of sight, so the far edge of the world is never seen.
4. The kaiju fades out when a wall squeezes the camera right up against it.

### Visual Direction & Size Cues (`#35`)

> **Current game.** How the look changes over the campaign is [#236](https://github.com/exokomodo/arcade/issues/236).

- Flat-shaded geometry with strong top-down silhouettes and a limited palette per planet (`home-look`, Ember, Frost, plus Cairn and Pelagos).
- Directional sun vector `#(0.55 0.6 0.58)` (normalized) shades terrain and sides; walking around a sphere naturally cycles between day and night.
- Scale cues: dust puffs rising and settling slowly, shrinking ground detail tiers as cells are outgrown, atmospheric halo transitioning into black space, and distant props fading seamlessly rather than popping.

---

## Spherical Gravity, Tangent-Frame Movement & Planet Terrain (`#7`, `#10`, `#12`, `#14`, `#15`)

### Equal Gravity Everywhere (`#211`)

Every world pulls at $g = 10\text{ m/s}^2$ on its surface, whatever its radius $R$:

- Gravitational parameter: $GM = g R^2$
- Escape speed: $v_{\text{esc}}(r) = \sqrt{2 GM / r}$
- Height to leave with a full jump: `leave-height` = $R / 8$

### Tangent-Frame Movement (`(kaiju sphere)`)

Orientation is never stored as latitude/longitude. Instead, a **frame** is an orthonormal pair `(up . ahead)` on the unit sphere, with `right = ahead × up`:

- `frame-walk` moves `angle` radians along the great circle toward unit screen direction `(mx, my)` and parallel-transports `ahead` along the sphere.
- `frame-turn` rotates `ahead` in the local tangent plane around `up`.
- Poles are completely ordinary points with no gimbal lock, snapping, or spin.

### Physics Split (`#10`)

> **Current game.** Walking and jumping are replaced by [#217](https://github.com/exokomodo/arcade/issues/217).

- **Kaiju locomotion:** Kinematic surface follower anchored to `terrain-radius` or building/rock roofs via `floor-radius` (`step-up = 0.2 × height`). Walking off a roof triggers a free fall; standing on a tall building protects from ground level until damaged.
- **Vertical flight / jumping:** Radial velocity-Verlet integrator (`fall-step`, $a = -GM/r^2$) played faster than real time once a jump would last too long. `fall-seconds` gives a fall's exact length, and `air-rate-for` sets one rate for the whole jump at takeoff: at most `6 s` for a full charge and `1.5 s` for a tap. A jump that doesn't escape turns back at the flight radius ($4R$).
- **Dominant body rule:** One planet's gravity applies at a time on the ground. In space, every world and moon nearby pulls (see [Open Space](#space-travel--space-kaiju-encounters-28-29-63)).
- **Future rigid bodies:** Loose debris, thrown boulders, and vehicles can adopt `spitball` rigid bodies with capped counts and per-body radial force if needed beyond analytic math.

### Seeded Cube-Sphere Quadtree Terrain (`(kaiju world)`, `#12`)


- **Topology:** Six equal-angle cube faces projected onto the unit sphere eliminate polar pinching.
- **Streaming:** Lazy quadtree nodes are created on first visit and cached in memory. Per-frame creation is capped at `split-budget = 12` (unlimited only on frame 0) so new ground refines over a few frames with zero stutter.
- **Natural size:** Up to Home's size, everything is as big as in real life. Past that, all lengths on a world are multiplied by `(natural-size)`, $R / 1{,}000\text{ m}$: 100 on Pelagia, 1,000 on Ember, 10,000 on Frost, and 100,000 on the Sleeper. So each of them is the same amount of work as a planet 1 km in radius, and as full. A kaiju arrives at `(arrive-height)`, $R / 80$, which is where it leaves the world before.
- **Cell resolution:** Finest level is `max-level = 9 + ceiling(log2(breadth))`, where `breadth` is $R / 2{,}000\text{ m}$ divided by the natural size. Finest ground cells are 3 to 6 m across up to Home's size, and half as wide as an arriving kaiju is tall on bigger worlds.
- **Terrain & climate:** Deterministic integer `hash` feeds sums of sine waves for hills, continents (added for planets wider than 2 km so orbital views read as landmasses rather than noise), and climate zones (water `sea = -20 m`, shore, temperate, forest, desert, polar ice above `|y| > 0.9`, mountains above `42 m`). `make-world` takes an optional theme (`moon`, `temperate`, `ocean`, `volcanic`, `glacial`, `living`) that reshapes those hills and picks the props: craters, domes, and antennas; ocean and islands; calderas and spires; snow ridges and crystals; hair and lumps in the skin.
- **Props:** Buildings, cars, trees, cows, and rocks keep their real-world heights up to Home's size. Bigger worlds have trees, beasts, reefs, and ruins to match their natural size, with domes in Pelagia's towns, and no cars or cows. There are beasts in their seas too, as kaiju wade there.
- **Towns by place:** Up to Home's size, a planet has `round(12 × breadth²)` towns on dry land, up to 300, each with a city plan. A bigger one is split into cells about 1,800 m wide (times the natural size), and whether a cell has a town, where, and how big follow from the seed and the cell alone. Only the capital, where the kaiju lands, is searched for. Finding the towns near a spot looks at that cell and the ones around it, so it takes as long on any of them.

### Cities (`(kaiju city)`, `#218`)

- **Plans:** A plan is flat, in meters east and north of a town's middle, and knows nothing about planets. Home's capital is 2.5 km across. Its 22 districts, main roads, and 8 landmarks are placed by hand: old town, downtown, midtown, suburbs, factories, parks, an army base, and a harbor on the sea to the south. Smaller towns are two main streets with shops, a church, and houses around the crossing.
- **Filling in:** Each block fills with buildings, alleys, street furniture, and road paint from the seed the first time something asks what is on it.
- **Sizes:** A floor is 3.3 m, a window bay 3 m, a door 2.3 m, a lane of old town 3.4 m, and a kerb 15 cm. The tallest tower is 250 m.
- **Roofs:** `city_test` checks that the roofs of each built-up district connect with the jumps of a 1.8 m, 4 m, and 6 m kaiju, that every road connects, and that no building stands on a road.
- **On the planet:** `(kaiju world)` finds dry ground by the sea for the capital, levels the ground under each town, and blends it into the hills around. Everything in a plan becomes a node like any other thing, so eating and standing on it work the same. The moon keeps its domes and antennas instead of towns.
- **Walls:** `(wall-near world up reach)` gives the nearest wall's distance, the way it faces, its roof, and what it belongs to. What has been eaten has no walls.
- **Stations and bases:** `plan-posts` lists the capital's five police stations and two army bases, and a small town's police station. Fort Halden is a district, and the others take over a block each.
- **Sewers:** `sewer-at?` is true under every road and alley. `plan-manholes` finds the ways in.
- **Sight:** `plan-sight?` tells whether a building stands between two points. `sight-clear?` in `(kaiju world)` uses it with what is left of each building, and outside towns checks the ground.
- **Detail:** Street furniture is drawn up to about 250 m away and shrinks from sight as the kaiju grows from 30 to 50 m. Past about 500 m buildings are plain boxes, and past that whole blocks are one box each, with only the tall buildings standing out. From 90 m tall, the kaiju eats and bumps into whole blocks.

### People & Traffic (`(kaiju crowd)`, `#219`)

- **Where:** Everything happens on a city's flat plan. People walk around their block on the sidewalk and cross at the corners. Vehicles drive on the right, from junction to junction, and trams keep to the widest roads. No planet or drawing is involved, so `crowd_test` can check that traffic keeps to the roads.
- **Lights:** One 26-second cycle runs the whole city. East-west roads are open for 10 s, then north-south ones, with 3 s to clear the junction after each. People cross in front of the traffic that is stopped.
- **How many:** At least 150 people and 60 vehicles in the capital, and a third of that in smaller towns, within `125 m + 4 × height` of the kaiju, up to 1.2 km. Those left behind are forgotten, and others turn up out of sight. The dev menu changes both numbers.
- **Panic:** From 0 to 1. Trouble, attacks, breath, a rival, and the kaiju itself cause it. It passes to those within 10 m at four fifths of its strength, and wears off in about 13 s. Above a quarter, each person runs, freezes, hides indoors, or films, and drivers head away or freeze at the wheel. Above a half, they ignore the lights too.
- **Killing and eating:** Nobody rises to the mouth on their own. Once tall enough (`#14`'s three-quarters rule, about 2.3 m), stepping on people crushes them underfoot in a burst of blood, stain, and remains and still counts as a meal; landing from a jump crushes them at any size. Claws kill at any size, tearing bodies into flying pieces that fall and stay in the street (feeding once tall enough). To eat someone whole, pick them up with `T` and click: they stay in the claw into the jaws, which spray blood and drop severed pieces. Breath burns (`fire`), freezes and shatters (`frost`), melts (`acid`), or bursts (`plasma`) whoever it touches.
- **Drawing:** One copy of a mesh each, whatever the size: a person below 20 m, a stream of dots below 120 m, and a string of lights above that. From 800 m there is no crowd.
- **Not kept:** Saves and snapshots leave people and traffic out.

### Destruction (`#14`, `#220`)

- **Crush threshold:** `crush-ratio = 0.75`. Anything whose current height is `≤ 0.75 × player-height` is immediately edible/crushable on contact.
- **Blocking:** Taller buildings and rocks block movement (moving away is always permitted so growth never traps the player). Trees and rocks lose height with each hit until they can be eaten.
- **Damage grid (`(kaiju wreck)`):** A building is a grid of cells, 3 m wide and deep and a floor high. A cell breaks whole once it has taken `wall-strength = 1.8` in all. What is left is walked on, bumped into, and drawn as a few boxes. An unbroken cell is solid, so buildings have no rooms until something breaks one open.
- **Force:** An attack hits with its power times the kaiju's height in meters, and running with `ram-force = 0.06` times that at full sprint, even from a standstill. So a man-sized kaiju needs several claws to open a wall, and from 30 m running is enough. That only goes for buildings up to `ram-tallest = 2` times its height, because it runs up taller ones. A charge hits with `charge` from the table by height times the kaiju's height, whatever the building's, and a footstep with `0.08 × footfall`. A sprint up a wall carries over holes about a body and a half high, and a climb without one goes into them.
- **Collapse:** A floor gives way when it has less than 40% as many cells as the fullest floor above it, or when the weight above is more than 18% of the building's width off the middle of what holds it. Everything above turns as one toward the gap, or away from the blow if there is no gap to speak of. It breaks the buildings, props, units, rival, and kaiju it lands on, which can set off the next one. What is too squat to fall over crumbles in place, as does anything that no longer touches the ground.
- **Rubble (`(kaiju rubble)`):** At most 48 pieces and 6 falling towers at a time. Everything the kaiju picks up becomes one, so it all flies, lands, and lies around the same way.
- **Doors and slabs:** Two in five ground floor cells that break leave a door behind, and about one in three blows that break four or more cells leave a flat slab.
- **Rebuilding:** Each building is whole again `rebuild-seconds = 1800` after its last hit, going up floor by floor in about ten steps, and only changes out of sight. Street furniture, trees, and animals keep `regrow-seconds = 60`. A kaiju that has outgrown its planet gets everything back after a minute, or it would starve.
- **Saves:** Damage is kept as runs of broken cells with the seconds since the last hit, for at most 4,096 buildings and 32,768 numbers. The most recent damage is kept. Rubble and falls under way aren't saved.
- **Blood and gore (`(kaiju gore)`, `#308`):** Living creatures (people, cows, beasts, soldiers, hunters, rivals, space kaiju, and horrors) bleed and leave remains; vehicles and machines never bleed. Blood sprays under gravity, stains the ground and building walls for minutes (wall stains disappear when their wall breaks), and coats claws, jaws, and feet, wearing off into bloody footprints or washing off in water. Stains, footprints, spray, flyers, and remains sit in their own capped pools (`blood-amount` and `blood-seconds` in the Tune tab) so they never evict breath marks, cracks, shards, or rubble, dropping the oldest out of view first. Remains scale with `(crowd-form height)`: whole bodies and severed pieces below 20 m (`people`), red smears from 20 to 120 m (`dots`), and stains only from 120 m (`lights`), while creatures large next to the kaiju still break into pieces.

### Globe Navigation, Biomes & Landmarks (`#13`, `#15`, `#71`)

- **Planned globe minimap (`#71`):** Orthographic spinning-globe widget displaying player position, explored biomes (farmland, forest, coast, desert, polar cap, volcanic highlands, capital city), towns, landmarks, and rival markers with proper polar handling.
- **Screen-edge arrows:** Always-legible off-screen pointers along the viewport border — **gold** for the space destination, **red/orange** for active army threats, and **purple** for the planet's rival kaiju.

---

## Eating & Growth

### Growth over Nine Stages (`(kaiju stages)`, `(kaiju growth)`, `#226`)

One table in `lib/kaiju/stages.sld` holds each stage's starting height, target hours, tallest food, and how many usual meals would fill it. A second list there holds what big rewards give. A test keeps the pacing tool's typical player at 30 hours or more, with every stage within a quarter of its target.

- **Stages are measured in doublings.** A share of a stage multiplies height by the same amount wherever in the stage the kaiju is.
- **Food:** a usual meal is 0.35 body heights tall. Anything else counts by the square of its size next to that, so the same food is worth less as the kaiju outgrows it:
  $$\text{meals} = \left(\frac{\text{volume}}{0.3\,(0.35\,h)^3}\right)^{2/3}$$
- **Outgrown worlds:** once a usual meal would be taller than anything in the world, the largest things there still count as one. When the kaiju is more than half as tall as the planet's radius, eaten things also grow back underneath it. Nobody runs out of food.
- **Digestion:** the stomach holds 5% of a stage, and digesting fills a stage at most 1.1 times as fast as its target. That is the limit on rushing.
- **Big rewards** are growth at once, on top of a full stomach: a ruler or the Prime Progenitor 15% of the stage, a world quest or a mission 8%, an eaten world 10%, and the first visit to a landmark 2%. Each counts once. Rivals and space kaiju give about 2% and mechs 1%, as they can be beaten again.
- **Molts:** a new stage bursts the old skin off with a flash, a roar, a shake, and a short freeze, heals the kaiju, and offers a perk. Flash Scale and Shake Scale apply.
- **Healing from meals:** half a point of health for each usual meal, and at most 3 from one thing.
- **No hunger meter:** Eating is purely rewarding momentum, never punitive upkeep.
- **Players who only follow the story** take much longer than 31 hours for now, about 112 by the tool's guesses, because there are only two missions yet.

---

## Modular Kaiju Editor, Animation & Character Stats (`#16`, `#17`, `#18`, `#19`, `#55`)

The editor (`C` / `Tab`) runs on an interactive turntable preview with unlimited undo, randomize, curated presets, and live claw, tail, and breath attack previews.

### Editing Surface

> **Current game.** The editor stays. Moves are learned over all nine stages since [#227](https://github.com/exokomodo/arcade/issues/227), arms among them. The other parts still unlock over the first three. Arm parts are fighting styles since [#224](https://github.com/exokomodo/arcade/issues/224).

- **Body proportion sliders (4):** `bulk`, `legs`, `tail`, and `jaw` reshape both silhouette and derived stats.
- **Modular part slots (6 × 4 choices):**
  - `head` (jaws, horns, crests, armored skull)
  - `arms` (claws, crushers, scythes, twin pairs, whip), which cost nothing and can be swapped in a fight
  - `back` (dorsal plates, spines, **glide wings**, energy sails)
  - `tail` (whip, club, spiked, thruster fin)
  - `breath` (flame sac, frost core, plasma conduit, acid gland)
  - `legs` (agile runner, heavy pillars, leaping digits, quadruped stance)
- **Complexity budget by stage tier:** **6 / 9 / 12 / 15** points (plain cosmetic variants cost 0; stronger functional parts consume budget).
- **Paint palettes (3 channels):** independent color palettes for **hide**, **belly**, and **plates**.
- **When to edit:** Quick-create at hatching, free experimentation (repaint, part swap, perk respec) at nests, and expanded complexity budgets at molts. New parts unlock from devouring rivals, exploring planets, and completing quests.

### Stats, Glide Wings & Breath Elements

- Proportions and parts drive **speed**, **toughness / armor**, **melee reach & power**, **breath capacity**, and **presence** (intimidation/roar radius).
- **Glide wings** make every glide go about four times as far, stretch jump hang time, and assist horizontal control and near-escape arcs.
- **Breath elements:**
  - `fire` — balanced sustained cone damage and burning structures
  - `frost` — slows rivals and chills hazards
  - `plasma` — high-energy concentrated beam punch
  - `acid` — armor/building-melting corrosion

### Procedural Animation (`#18`)

> **Current game.** Extended by [#217](https://github.com/exokomodo/arcade/issues/217) to lean, stretch, and land with the new movement, and by [#223](https://github.com/exokomodo/arcade/issues/223) for each size.

- Stride phase advances inversely with height (`stride-rate`, about `5` radians per body height, easing off at a small kaiju's speeds so its legs don't blur), keeping giant steps ponderous and small steps snappy.
- Custom geometry renders all equipped parts on both the player and distinct per-planet rival builds.
- Attack poses, bite dips, wind-ups, and breath emission anchors derive from body height and facing angle so any valid build animates cleanly.

---

## Combat, Damage, Defeat & Opposition (`#23`, `#24`, `#25`, `#26`)

### Player Combat Kit (`(kaiju combat)`, `(kaiju attack)`, `#224`)

- **Combos:** Light attacks (left click or `F`) run through the style's string, and a heavy one (right click or `Y`) ends it with a move picked by how many light ones came before. The next has to come within `combo-seconds = 0.45`. The moves are a claw (`0.26 s`, `claw-ahead = 0.7 h`, `claw-reach = 0.42 h`, power `0.3`), a tail spin (`0.45 s`, all around `tail-reach = 0.8 h`, power `0.45`), a smash (`0.48 s`, power `0.72`), and a launch (`0.42 s`, 0.6 of a smash).
- **Styles** scale those numbers and have a string of their own. Keys `1` – `5` swap them at any time, mid-combo included:

| Style | Light string | Heavy after 0, 1, 2… light ones | Claw power, time, reach | Against armor |
| --- | --- | --- | --- | --- |
| Claws | claw, claw, spin | smash, spin, launch | `1.0`, `1.0`, `1.0` | `1.0×` |
| Crushers | claw, claw, smash | smash, launch, smash | `1.6`, `1.7`, `1.05` | `1.6×` |
| Scythes | claw, claw, spin, spin | spin, smash, launch, spin | `0.9`, `1.35`, `1.4` | `0.8×` |
| Whip | claw, claw, claw, spin | smash, launch, launch, smash | `0.8`, `1.3`, `1.0`, at the nearest enemy ahead up to `whip-length = 2.6 h` | `0.8×` |
| Twin pairs | claw ×4, spin | smash, spin, launch, launch, launch | `1.0`, `1.0`, `1.0`, on top of the part's own bonuses | `1.0×` |

- **In the air:** A launch throws ground units and rivals up to `1.5 h` long `launch-bodies = 2` body heights up for `launch-seconds = 1.4`, at every size, and the kaiju leaps along. A light attack that hits up there holds both level for half a second, `air-hits = 5` times a jump. After landing, an enemy can't be launched again for 3 s.
- **Streak:** Every hit on an enemy within 2 s of the last adds 3% damage, whatever it is made with, up to 30%.
- **Dodge** (`X` on the ground): `dodge-length = 2.5` body heights in `0.25 s`, safe for `dodge-safe = 0.35 s`, and again after `0.6 s`. It cancels an attack but keeps the combo. The air dash is safe for as long.
- **Lock-on** (`Z` or middle click): holds the camera, attacks, and throws on the nearest enemy within `40 m + 12 h`, and moves on when that one falls.
- **Enemies take turns:** At most `attackers = 3` prepare an attack at once, and a fighting rival has one of those places. Every kind of unit shows its attack `0.7 s` ahead, and mechs `1.1 s`.
- **Eating for health:** A unit at 35% health or less can be picked up and eaten for 6 to 30 HP by size. A rival at 15 HP or less is devoured with `T`.
- **Airborne slam:** A heavy attack in mid-air dives at `5-body` jump speed, emitting a shockwave of radius `0.9–1.4 h` scaled by fall duration. From a heavy body a shockwave rolls on from there, `4 h` out in `0.8 s` from 40 m. It shears buildings and lowers other things to between 35% of their height and all of it, by distance, and hurts units less the further out they are. It feeds nothing and doesn't reach rivals.
- **Breath attack** (`E`, and right click in space): cone of length `2.4 h` (`in-flames-scaled?`), scaled by the build's breath length and width, as are the flames drawn. Gauge burns for `2.5 s`, pauses `0.5 s` after release, refills in `5.0 s`, and requires `0.2` level ("spark") to reignite.
- **Health & recovery:** `100` HP baseline. Staying unhurt for `calm-seconds = 6.0` heals `+3.0 HP/s`; eating also heals.
- **Defeat (`height-after-defeat`):** Loses 3% of the stage, never going below where the stage began — **never drops a stage**. Ground defeat wakes at the egg; space defeat wakes on the departure planet with full planet state preserved.

### Grabbing, Carrying & Throwing (`(kaiju grab)`, `#222`)

- **One size rule:** Anything whose longest side is at most `grab-length = 1.5` body heights can be lifted, from a person to a moon. `T` reaches `grab-reach = 1.1` body heights, further than the jaws, and keeps trying for 0.25 s after a press. Of two things within reach it takes the longer one if that isn't much further off. What an enemy threw goes before anything else.
- **Carrying** works at a run, in the air, and on walls. Being knocked out or leaving for space drops it. In space, asteroids and moons can be held and thrown.
- **Throwing:** Speed is that of a jump `throw-bodies = 10` body heights high, times 1.35 for something tiny and down to 0.65 for something as big as the kaiju, plus half its running speed. The camera sets the angle, from 25° down to 45° up. The arc comes from the same steps the flight takes. The longest throws are sped up to land within about 4 s, and what goes higher than the flight limit is gone.
- **Force:** A tenth of its size (the cube root of its volume) times its speed, against walls, units, traffic, and rivals. One throw takes at most as much from a rival as a blow of power 1. A thrown tank that survives the landing drives on. Thrown or knocked-away people, animals, soldiers, and hunters tumble under gravity, break with a blood stain where they hit a wall or the ground, and stay there; heavy thrown objects and falling buildings crush anyone underneath into stains and pieces.
- **Uses** go by what it is, or else by shape: clubs (long), fists (a car torn in two), shields (flat), boards (a bus, tram, or train, ridden at `board-speed = 1.35`), and plain things to bash with. A shield stops 80% of what comes from the front.
- **Wear:** A club lasts about 15 hits, fists 20, and anything thrown 4 throws, except plain rubble. A shield wears by the damage it is hit with. All of it scales with `wear`.
- **Enemies throw back:** A fighting rival or a giant mech picks up a loose piece near it, holds it up for 0.9 s with a red ring where it will land, and throws it. It costs up to 30 HP by size and speed, and can be shielded or caught.
- **Rivals can't be carried**, but a weak one can be devoured with the same key. Giant mechs follow the size rule once they are weak.

### The Hunt (`(kaiju hunt)`, `#225`)

- **What they know:** The hunt is `unseen`, `searched`, or `seen`. Trouble raises the alert but brings nobody until a witness's call goes through (2.5 s), a unit sees the kaiju, or it damages a station or base. From 40 m everyone sees it, so trouble reports itself.
- **Seeing:** Each unit looks about four times a second, up to 110 m, 180 m from the air, or 6 heights, whichever is further, and only along a clear line. It attacks only what it sees.
- **Losing them:** After 2 s out of everyone's sight the kaiju is lost. Units go to the last place it was seen and search within 40 m of it, and 4 m further every second up to 220 m. The alert falls by 0.12 a second after 6 s without trouble, though not while a kaiju below 40 m is seen. At zero the search ends and units leave once they are off screen.
- **Hiding places:** Alleys, buildings, and roof edges work through the line of sight. Below 6 m the sewers do too: no one sees or hurts it there, and it can't jump, attack, grab, or eat.
- **Arriving:** Every unit sets out from the nearest station (police, armed police, special hunters) or base (the rest) that is in action. Road units follow the streets by `crowd-aim!`, which counts for each street how many turns it is from the goal, so any number of units can share one search. Helicopters take off from the base. Jets and mechs come from its direction. Outside towns, units come from the nearest town, and on worlds bigger than Home from any side.
- **Raids:** Knocking 12 wall cells out of a station or base, or eating one of its buildings, puts it out of action for 300 s. Its district then gets half the units, less often, from the next one.
- **Special hunters** stand `1.1×` the kaiju's height, one at a time, from alert 2.5 while it is below 40 m. They run at 0.8 of a sprint for their size, climb at half of that, and warn 0.7 s before a swipe.
- **Kept:** Snapshots hold the hunt and the raids. Ordinary saves start from rest with nobody looking, like the alert before.

### Missions (`(kaiju mission)`, `#228`)

- **Data:** A mission has a place where it starts, the stage it opens in, the mission that comes before it, points, and steps. A step has a goal and its text, and may name a place, a count, a time, enemies, an alert level, and lines. The seven goals are reach, eat, destroy, beat, protect, survive, and escape.
- **Checkpoints:** Every step starts at one, which autosaves. Going down, running out of time, or losing what is protected goes back there in about 3 s, with full health and no growth lost.
- **Enemies** of a step come from a set distance and stay until it is over. More come 4 s after the last falls, if the step still needs them. When something is protected they go for it, and each one within 45 m wears it down.
- **Story:** Lines come over the radio, in the news, or as shouts, one after another. The kaiju has none, and a retry doesn't repeat them.
- **Reward:** Growth of 8% of the stage and points for moves, once per mission. The points join the ones from fights, and saves hold what is left of them.
- **Later missions** come with [#230](https://github.com/exokomodo/arcade/issues/230) and after. `mission_walk_test` plays every mission in the list and needs no changes for new ones.

### Army Escalation (`(kaiju army)`, `#25`)

Wrecking buildings and cars raises `alert` (`0.0 → 5.0`). Units wanted: `floor(1.7 × alert)`. Below 40 m a higher alert brings the next kinds in the row and leaves out the first.

| Height | Active Unit Roster |
| --- | --- |
| `< 6 m` | Police cars, armed police |
| `6 – 14 m` | Police cars, armed police, soldiers with rockets, armored cars, tanks |
| `15 – 39 m` | Armed police, soldiers, armored cars, tanks, helicopters |
| `40 – 79 m` | Tanks (ground, close in & hold range), Helicopters (circling mid-altitude) |
| `80 – 199 m` | Tanks, Helicopters, Jets (high-speed strafing passes) |
| `200 m+` | Helicopters, Jets |
| `250 m+`, alert `≥ 3.5` | One giant defense mech at a time, as well as the above |
| `40 m+`, on water | Destroyers, more often as alert rises and on ocean worlds (`spawn-kind`) |

- Range and speed scale smoothly with kaiju height so units remain readable threats before tapering off.
- **Destroyers** stay on water, cruise side-on once in range, and lob three-shell salvoes that bracket the target.
- **Toughness:** A unit has `7 × (size / h)²` HP, against `40` times a blow's power, and none once it is under half the kaiju's height. So a tank takes several blows at 3 m and is trampled at 20 m.
- **Giant mechs** stand `0.55×` the kaiju's height with `200` HP (a base claw does `12`). Every attack has a `1.1 s` telegraph: a twin-cannon salvo from range, or a stomp shockwave (radius `1.8×` its height) that jumping clears. Beating one gives 1% of the stage at once, and a meal.
- Shells take ~0.7–1.2 s to arrive so moving players can dodge; impact damage falls off as $\sqrt{h_{\text{ref}} / h}$.
- Off-screen threats display directional arrows at the viewport edge.

### Ground Rivals (`(kaiju rival)`, `#26`)

> **Current game.** Rivals in the city come with [#230](https://github.com/exokomodo/arcade/issues/230), and packs on Ember with [#238](https://github.com/exokomodo/arcade/issues/238).

- Appear starting at `25 m` (strays at `0.8–1.25×` player height), marked by a **purple edge arrow**.
- **Behavior:** Roam, slowly grow (`+0.1%/s`), and heal until approached (`< min(3.5 h, 1.75 R)`) or provoked by damage; walking far away breaks aggro.
- **Telegraphed moves:** Ground highlights red before every strike:
  - `claw`: `0.65 s` wind-up, `1.0 s` total — cleared by hopping (`lift ≥ 0.15 h`) or sidestepping.
  - `tail`: `0.8 s` wind-up, `1.35 s` total — cleared by hopping (`lift ≥ 0.15 h`).
  - `launch`: `0.85 s` wind-up, `1.3 s` total, over the same ground as the claw — knocks the player into the air.
  - `fire`: `1.0 s` wind-up, `2.3 s` total, `7.0 s` cooldown — cleared by jumping high (`lift ≥ 0.6 h`) or stepping out of the cone. The cone, its flames, and its warning all scale with the rival's breath length and width.
- **Combos:** After a claw it carries on without a rest, with what its own arms do (`foe-chain`), a full wind-up before each blow. It can be launched and juggled like a unit, rulers and the Prime Progenitor included.
- **Breath elements:** Frost breath slows the player's walk by `20%` for `1.5 s`. Rivals with stronger breath, such as acid, bring down buildings faster.
- **Stray builds (`rival-build-for`):** Home a balanced fire breather, Ember a fire brute, Frost an armored frost flier, Moon a spring-legged plasma leaper, and Pelagia a gliding acid swimmer.
- **Defeat & devour:** Falling rival stays devourable for `90 s`. Walking over it restores `100` HP and gives 2% of the stage, times `clamp(h_r / h_p, 0.1, 1.5)` and any rival feast bonus. A ruler gives 15% (next rival spawns `120 s` later).

### Planetary Rulers & the Prime Progenitor (`#104`)

> **Current game.** Each ruler is rebuilt with its world: Gorrak in [#231](https://github.com/exokomodo/arcade/issues/231), Thalassor in [#237](https://github.com/exokomodo/arcade/issues/237), Cindermaw in [#238](https://github.com/exokomodo/arcade/issues/238), and Hoarfang and the Prime Progenitor in [#239](https://github.com/exokomodo/arcade/issues/239). The victory summary and New Game+ move to [#241](https://github.com/exokomodo/arcade/issues/241).

- **Rulers:** The first rival on each planet is its named ruler, and it returns until it has been beaten once. Then strays take over. Each has its own build, size relative to the player, and toughness (divides damage taken). A nameplate shows while it fights.

| Planet | Ruler | Size | Toughness | Look |
| --- | --- | --- | --- | --- |
| Home | Gorrak, Tyrant of Home | `1.05×` | `1.2` | Horns, spines, bone club, fire |
| Ember | Cindermaw, Ember Warlord | `1.15×` | `1.4` | Armored quadruped, crushers, plasma |
| Frost | Hoarfang, Glacier Warden | `1.20×` | `1.4` | Carapace, scythes, twin fins, frost |
| Moon | Selene, Ridge Stalker | `0.90×` | `1.1` | Gaunt long-legged hopper, whip tail, acid |
| Pelagia | Thalassor, Tide Sovereign | `1.10×` | `1.3` | Frilled, finned, low-slung, acid |

- **Prime Progenitor trigger:** On Frost, once Hoarfang has fallen, for a kaiju in the Frost stage (Stage 7, `≥ 125 km`), until it has been devoured. Anything tall enough to land on Frost is. It replaces a roaming rival at once, and lets a fight or a meal finish first. It appears within `30 s` even if a rival was just beaten.
- **Phases** (`1.2×` size, toughness `2.0`), set by its health:
  1. Claw, tail, and frost breath at normal speed.
  2. **Enraged, below 50%:** moves play `1.35×` faster, rests drop from `0.7 s` to `0.4 s`, and it adds the `stomp`: a `1.0 s` wind-up at normal speed, then a shockwave `1.4 h` all around, cleared by hopping (`lift ≥ 0.15 h`).
  3. **Desperate, below 25%:** `1.6×` faster, `0.1 s` rests, and a stomp half the time.
- **Losing:** The player wakes still in the same stage, and the Progenitor returns after `30 s` at full health. Its body never expires.
- **Victory:** Devouring it saves the game and opens the summary, with *Keep Roaming* and *New Game+*. New Game+ hatches at 1.8 m under a new seed and keeps the whole build recipe, even beyond the Stage 1 budget. Perks, mastery, quests, and the campaign record start over.

---

## Space Travel & Space Kaiju Encounters (`#28`, `#29`, `#63`)

### Open Space (`(kaiju space)`, [#233](https://github.com/exokomodo/arcade/issues/233))

One space holds every world, at the fixed places in `body-place` in `(kaiju solar)`, and positions are meters from the middle of Home. Everything the kaiju does is counted in its own heights, so space feels the same at every size. Coming near another world makes that one `here`, which nothing on screen shows.

- **Strokes:** `W` pushes where the camera looks for 45% of each `0.9 s` stroke, up to `swim-speed`, and `A` / `D` push sideways. A stroke turns the kaiju but never slows it. `S` brakes.
- **What it learns (`swim-level`):** on the first trip it swims `4` heights a second and turns slowly. Pelagia teaches hard strokes (`Shift`), Ember steering in a glide, Frost surging out of a roll, and the Sleeper top speed.
- **Rolls:** `Space` rolls aside at `9` heights a second for `0.25 s`, with `0.4 s` in which nothing hits and `1.2 s` before the next.
- **Kicks (`kick!`):** `Space` beside a rock or moon adds `4` heights a second toward where the camera looks. Loose rocks go the other way.
- **Pull (`pull-of`):** out to eight radii, never more than `2.5` heights per second squared, so it can always be swum away from. It is set by feel and is far weaker than on the ground. Swinging closely around something adds speed as the angle grows. Swings and kicks top out at three times the swimming speed.
- **Crossing times:** at the size a trip first becomes possible, each takes from 2 to 5 minutes. `space_test` swims all of them.
- **Asteroids:** made row by row (`row-gap = 2.5`) from the seed ahead of the way it swims, and gone `36` heights behind. None appear within three radii of a world.
  - `pebble` (gold): food.
  - `small` (brown): claws, tail, or breath break it. `7` damage when hit at speed.
  - `big` (gray): too tough to break, but it can be knocked away, kicked off, or thrown. `14` damage when hit at speed.
- **Moons (`moons-of`):** four around each world, from 4% to 30% of its radius. They pull, and the smaller ones can be thrown. Once their world is eaten, they are gone from the next trip on.
- **Grabbing and throwing:** `T` holds anything `graspable?` in `(kaiju grab)`. `space-throw-speed` adds the kaiju's own pace, and what it throws breaks rocks and hurts space kaiju.
- **Landing:** `X`, or swimming close to a world that is too big to eat, starts a dive to the spot the camera looks at. The view eases from space to the ground over `1.5 s`, and steering moves the spot until it lands. A world that is too big holds the kaiju off at three radii.
- **Planetary rings:** Tilted ice rings around Frost and ash rings around Ember, fading in with `spaciness`.
- **Speed lines:** Drawn when it goes much faster than it can swim, except with reduced motion on.

### Eating Worlds (`(kaiju devour)`, [#234](https://github.com/exokomodo/arcade/issues/234))

A world becomes solid and edible at `eat-height`, when its diameter is three quarters of the kaiju's height. Eating one takes three steps of 45 seconds of work each, which comes to 2 to 5 minutes with the interruptions, at any size.

1. **Crack:** claws, tail, and breath split the crust, and glowing cracks spread over it.
2. **Tear:** `T` takes hold, and holding `S` pulls the pieces apart.
3. **Swallow:** the kaiju fits between the pieces. Holding `W` while looking at the core draws it in.

- **Defenders:** every `8 s` something is thrown from orbit, and a space kaiju comes once the crust is broken. A real blow shakes the kaiju off, sets it back `4 s`, and stops the work for `1.5 s`, but never undoes a step.
- **Leaving:** more than `10` heights away, the world closes up again as fast as it was opened.
- **What it gives:** 10% of a stage at once, full health, and the move of its ruler, who goes down with it.
- **What is left:** its debris, which can be eaten, thrown, or kicked off. The world and all that was kept about it are gone from space, the star map, and the save.
- **Home** can be eaten or spared like any other. The campaign record remembers which, and the victory summary says so, for the endings in [#241](https://github.com/exokomodo/arcade/issues/241).
- **Frost:** eating it with the Prime Progenitor still on it counts as devouring that too, so no one can lose the way to win.

### Space Kaiju Encounters (`(kaiju encounter)`, `#29`, `#63`)

> **Current game.** Their fights move to the combat of [#224](https://github.com/exokomodo/arcade/issues/224). The vast horrors are [below](#vast-horrors-kaiju-horror-235).

One may come along on every stretch of `encounter-gap = 400` heights, one at a time. `(encounter-roll seed n height)` decides from the seed which species it is, or that nothing comes. They turn back near a world.

#### Ground-to-Space Ability Carryover

| Ground Ability | In Space |
| --- | --- |
| Claw combo (`F` / Left click) | Carries over — smashes small rocks and strikes nearby space kaiju |
| Grab and throw (`T`) | Carries over: asteroids and moons. Takes hold of a cracked world |
| Tail spin | Carries over — 360° knockback / rock-clear sweep |
| Breath cone (`E` / Right click) | Carries over — burns small rocks and damages space kaiju |
| Jump (`Space`) | Replaced by a roll in which nothing hits, or a kick off a rock or moon |
| Airborne slam & roof standing | Not applicable (no ground plane) |

#### Three Space-Dwelling Species

| Species | Body Radius (`size`) | Max HP | Top Speed | Signature Style |
| --- | --- | --- | --- | --- |
| `'void-stalker` | `1.1` | `80` | `1.2×` | Agile ambush predator favoring fast `ram` lunges |
| `'nebula-leviathan` | `1.75` | `130` | `1.12×` | Heavy cruiser favoring sweeping `breath` arcs |
| `'moon-wurm` | `3.2` (diameter `6.4`) | `200` | `1.05×` | Colossal leviathan large enough to be mistaken for a moon; favors `hurl`ing asteroids and devastating rams |

#### Combat Rules, Recoil & Escape

- **Mood state machine:** `'approach` → `'stalk` → `'attack` → `'retreat` / `'dead`.
- **Telegraphed moves:** Every attack winds up cleanly (`0.55–1.05 s`) before triggering:
  - `(ram direction dmg)` — one-shot high-speed lunge.
  - `(breath direction range dps)` — sweeping elemental cone across the active duration.
  - `(hurl velocity radius dmg)` — leads and launches a rock like any other: it can be smashed, dodged, or knocked away.
- **Mutual recoil (`apply-recoil` / `encounter-recoil!`):** Collisions and heavy blows apply equal-and-opposite impulses along the contact axis, decaying smoothly with exponential drag.
- **Outrunning:** All three species are a little faster than the kaiju swims without trying (top speed in the table, next to `swim-speed`), and slower than hard strokes, kicks, and swings. Left `22 + 1.5 × size` heights behind, they give up (`'retreat`).
- **Defeat & devour reward (`encounter-reward`):** Reducing HP to `0` transitions to `'dead`. Devouring one gives 2% of the stage, times `clamp(size / 2, 0.5, 1.5)` and any rival feast bonus.

### Vast Horrors (`(kaiju horror)`, `#235`)

Six originals, each with three phases and a fight of its own. Lengths count in a `unit`, the kaiju's height when they meet. The Passerby and the Attention are giants: in phase 1 their unit is 30 times that and nothing hurts them. From `12,500 km` they start at phase 2, as prey.

| Horror | First met | Phases | What beats it |
| --- | --- | --- | --- |
| `'passerby` | `12.5 km` | Going by, following, on its own tail | Tearing links off the tail, or a thrown rock |
| `'attention` | `125 km` | Elsewhere, turning, fixed on you | Getting out of its gaze, and rocks at its back |
| `'hush-reef` | `1,250 km` | Asleep, stirring, all together | Tearing pieces off and eating them |
| `'moonlimb` | Last stage | Gathered, reaching, bare | Knocking moons loose and throwing them back |
| `'likeness` | Last stage | Learning, your shape, more of you | Hitting it while it strikes |
| `'inner-room` | Last stage | Open, closing, falling in | Tearing its cords, then leaving by a mouth |

- **When they come (`horror-due`):** the first three once each, at the height above. In the last stage they take every other stretch, uneaten ones first.
- **Motion:** `wobble` adds sines whose periods share no common multiple, so a body never comes back to an earlier pose. `(kaiju horror_body)` builds each from balls, beams, and triangles.
- **Blows:** `horror-hide = 0.16` of a claw, tail, or breath gets through. Thrown rocks count in full.
- **Leaving:** they give up 34 units away, or 5 for giants in phase 1. The Inner Room does not once it is falling in, since the collapse is the fight.
- **Reward:** devouring one gives 5% of the stage, and 0.3 times that for a kind already eaten.

---

## Molt Perks, Skill Mastery & World Quests (`#20`, `#69`)

> **Current game.** Since [#227](https://github.com/exokomodo/arcade/issues/227) new perks turn up at every stage from 2 to 9, and moves are learned with points. Parts other than arms, and their budget, still stop growing early. World quests stay until the story's missions replace them, from [#230](https://github.com/exokomodo/arcade/issues/230) on.

Each system owns exactly one job so progression never collapses into redundant numbers:

- **Size (height & stage):** What can be eaten, enemy tiers, and which planets are escapable.
- **Modular parts:** Which abilities and elemental tools are equipped.
- **Molt perks:** At each stage molt, choose 1 of 3 build-defining perks (freely respeccable at nests).
- **Skill mastery:** Use-based progression across core actions (devouring, melee strikes, breath, flight/dodging, resilience).
- **Diegetic world quests (`#69`):**
  - *Rival Challenge* — topple an apex challenger marked across the globe.
  - *Dying Forest* — answer an ecological shift tied to destruction and regrowth.
  - *Orbital Signal* — trace a beacon linked to the origin of the planet-seeding eggs.

---

## Saves & Creature Build Sharing Codes (`#21`, `#37`, `#67`)

### Atomic Versioned Save Format (`#37`, `#67`)

- **Location & slots:** Three slots stored under `$HOME` with autosave at mission checkpoints, molts, and landings.
- **Atomic writes:** Always write to a temporary file and rename into place so a crash never corrupts the prior save.
- **Schema & recovery:** Every file starts with an explicit format version number. This is version 3 ([#212](https://github.com/exokomodo/arcade/issues/212)). Versions 1 and 2 cannot continue, but offer their body for a new run, and only a manual save replaces them. Damaged files are refused and leave the current game as it was.
- **Campaign:** Height with its stage, play time per stage, finished missions, the last checkpoint, learned moves, points, city damage, and eaten planets. IDs are checked only for shape. A checkpoint in a mission that the game no longer has is dropped on loading.
- **Compact planet deltas:** Each planet stores only its `seed` plus a bounded delta log (destroyed landmarks/buildings, craters, defeated rivals, quest flags). Oldest small changes drop first if a size limit is hit. Away planets advance in one coarse catch-up step upon return rather than simulating off-screen.

### Creature Build Sharing Codes (`#21`, `#67`)

- Compact encoded text strings (recipe only, never meshes) storing format version, 4 body proportions, 6 part slots, and 3 paint colors.
- **Untrusted input rule:** Import parses strictly as data (never evaluated code) and clamps/validates every version tag, part ID, and slider bound against the active catalog.
- `$HOME/.kaiju-rivals.scm` holds up to 32 codes, one per line, that seed roaming planet rivals. The editor's `SAVE AS RIVAL` adds to it; invalid lines are ignored.

---

## Controls, HUD, Audio & Comfort Settings (`#33`, `#34`, `#36`, `#40`, `#73`)

### Controls

> **Current game.** Movement is replaced by [#217](https://github.com/exokomodo/arcade/issues/217).

| Action | Ground | Space | Editor (`C` / `Tab`) |
| --- | --- | --- | --- |
| Move / Steer | `W` `A` `S` `D` (camera-relative) | `W` `A` `D` (swim), `S` (brake) | Mouse drag turntable |
| Run / Hard strokes | `Shift` | `Shift`, from Pelagia on | — |
| Turn View | Mouse, or `Q` / `R` | Mouse, and `Q` / `R` to bank | `Q` / `R` or drag |
| Jump / Roll | `Space` (hold to charge) | `Space` (roll, or kick off a rock) | — |
| Light Attack | Left click / `F` | Left click / `F` (smash / hit) | Live attack preview |
| Heavy Attack | Right click / `Y` (air slam) | `Y` | — |
| Change Arms | `1` – `5` | — | Parts tab |
| Dodge / Dive | `X` (dash in the air) | `X` (dive to the spot in view) | — |
| Lock On | `Z` / middle click | — | — |
| Breath Attack | `E` | Right click / `E` | Live breath preview |
| Grab / Throw | `T` | `T` | — |
| Wear or ride what is held | `H` | — | — |
| Mute Audio | `M` | `M` | `M` |

Gamepad support follows the same action layout once added to Komodo in `exokomodo/summa`.

### HUD & Menus (`#34`)

> **Current game.** [#236](https://github.com/exokomodo/arcade/issues/236) makes the text drift.

- All widgets lay out dynamically from live `(km/width)` and `(km/height)` so small windows and fullscreen both work cleanly.
- Always visible: health, breath gauge, height/stage, how much of the stage is done and what the last bites gave (`MOLT`), current planet's height-to-leave target, whether it is unseen, searched for, or seen (an icon and a word as well as a color), the alert, and edge arrows.
- Pause menu includes a visual size comparison chart (house, tower, mountain, planet) and settings.

### Audio (`sounds/make_sounds.py`, `#36`, `#73`)

> **Current game.** [#223](https://github.com/exokomodo/arcade/issues/223) extends pitch to every size, and [#236](https://github.com/exokomodo/arcade/issues/236) adds the change toward drones and silence.

- Existing procedural WAV set: `step`, `eat`, `smash`, `land`, `jump`, `swing`, `shot`, `boom`, `fire`, plus gore impacts `crunch`, `tear`, and `splat` (`#308`).
- **Size-to-pitch scaling:** `clamp((1.8 / height)^0.16, 0.45, 1.0)` with subtle per-call jitter (`±9%`) gives larger kaiju deeper, heavier voices.
- Rival roars and elemental breath layers (`frost`, `plasma`, `acid`) (`#73`).
- **Ambience (`#108`):** seamless `wind` and `space_amb` loops, blended by how far the camera has moved into space.

### Accessibility & Comfort Settings (`#40`, `#73`)

> **Current game.** [#233](https://github.com/exokomodo/arcade/issues/233) and [#236](https://github.com/exokomodo/arcade/issues/236) add their own.

- **Motion & camera:** Screen-shake intensity slider, camera sway, mouse sensitivity, inverted look, and field of view. The camera never turns by itself.
- **Visual clarity:** Reduced flashing toggle for breath and explosions; no state signaled by color alone (edge markers pair red, purple, magenta, and gold with a chevron, horned diamond, four-point star, and ringed circle, each labeled).
- **Input & defaults:** Hold-vs-toggle options for sprint/breath, held by default; gentle defaults that players can dial up.

---

## Architecture, Performance Budgets & Testing Strategy (`#38`, `#39`)

### Library Layout

Pure R7RS Scheme libraries under `kaiju/lib/kaiju/` hold all rules so they run and test headless without a window; `kaiju/main.scm`, with the `kaiju/render/` and `kaiju/overlays/` files it includes, owns only input, rendering, audio triggers, and mutable frame glue.

| Library | Status | Responsibility |
| --- | --- | --- |
| `(kaiju sphere)` | Live | Planet radius/gravity, tangent frames, velocity-Verlet fall |
| `(kaiju walls)` | Live | Taking hold of walls, running and climbing on them, corners, tops, and jumping off |
| `(kaiju camera)` | Live | Camera angle and distance, staying out of walls and the ground, haze distance |
| `(kaiju view)` | Live | Ground, building, and prop shapes as mesh triangles |
| `(kaiju crowd)` | Live | People and traffic on a city plan: walking, driving, lights, and panic |
| `(kaiju gore)` | Live | Blood spray, ground and wall stains, bloody footprints, claw-to-jaw bites, flying and lying body pieces, and separate capped pools |
| `(kaiju city)` | Live | Plans of the capital and smaller towns: roads, districts, blocks, buildings, and walls |
| `(kaiju wreck)`, `(kaiju rubble)` | Live | Damage to buildings and what holds them up, loose pieces, and falling towers |
| `(kaiju grab)` | Live | What can be lifted, throws and their arcs, and clubs, fists, shields, and boards |
| `(kaiju world)` | Live | Cube-sphere quadtree terrain, climate, towns on the planet, props, wall and roof collision |
| `(kaiju combat)` | Live | Fighting styles, combos, launches and juggles, attack turns, and eating for health |
| `(kaiju attack)` | Live | Breath gauge state machine, claw/tail/flame hit volumes, jump charge, ray aim |
| `(kaiju army)` | Live | Alert scaling, AI for police, soldiers, vehicles, aircraft, ships, mechs, and special hunters, damage fade |
| `(kaiju hunt)` | Live | What the hunters know, how far they see, stations and bases, raids |
| `(kaiju mission)` | Live | Missions as data, their goals, checkpoints, and waves of enemies |
| `(kaiju rival)` | Live | Surface rival AI, telegraphed moves, size-scaled combat, defeat & devour reward |
| `(kaiju campaign)` | Live | Run record for the victory summary, saves, and New Game+ |
| `(kaiju space)` | Live | Swimming in 3D, pull and swings, rolls, kicks, bumps, seeded asteroids and moons, views without an up |
| `(kaiju devour)` | Live | The steps of eating a world, how it heals, and how it is defended |
| `(kaiju encounter)` | Live | Space kaiju species, deterministic spawning, telegraphed attacks, recoil, escape, rewards |
| `(kaiju horror)`, `(kaiju horror_body)` | Live | The six vast horrors: when they come, their phases and fights, and their bodies |
| `(kaiju build)` | Live | Body proportions, parts, budgets, palettes, and stats |
| `(kaiju map)`, `(kaiju monument)` | Live | Globe minimap, biomes, and landmark monuments |
| `(kaiju stages)` | Live | The nine stages, their target hours, and every number that paces growth |
| `(kaiju growth)` | Live | What food and big rewards are worth, digestion, and what losing costs |
| `(kaiju pacing)` | Live | Estimated hours per stage, and the assumptions behind them |
| `(kaiju powers)` | Live | Moves to learn, their stages, prices, and rulers, and what gives points |
| `(kaiju progression)` | Live | Skill mastery, molt perks, world quests, and planet affinity |
| `(kaiju save)` | Live | Atomic saves and share codes |
| `(kaiju solar)` | Live | The six worlds to land on and ten to eat, orbits, and routes |
| `(kaiju tuning)` | Live | Numbers tuned by feel, which the dev menu and console change |
| `(kaiju yard)` | Live | Test yard layout and movement readouts |

### Performance Budgets (`#38`)

> **Current game.** The crowd caps are replaced by [People & Traffic](#people--traffic-kaiju-crowd-219).

- **Target:** 60 FPS (`16.6 ms` frame budget) in `-c opt` builds.
- **Terrain & visibility:** at most two ground meshes built and `split-budget = 12` newly allocated quadtree nodes per frame, horizon culling, shrinking/removing outgrown detail levels, and idling off-screen planets during spaceflight.
- **Entity caps:** Bounded active army units (`≤ 8` at max alert), one ground rival per planet, at most one active space encounter or vast horror at a time, expiring flame/puff particle pools.
- **C offload rule:** Keep policy and rules in Scheme; move inner per-vertex / per-triangle loops into Komodo C calls if profiling shows Scheme exceeding frame budget.

### Testing Strategy & Runtime Hygiene (`#39`)

- **Runtime rules:** Pure R7RS libraries avoid `vector-map` and never pass negative bases to `expt` (ensuring deterministic portable execution in Komodo's Scheme runtime).
- **Automated Bazel suite (`bazel test //kaiju/...`):**
  - Library unit tests (`sphere_test`, `world_test`, `city_test`, `crowd_test`, `attack_test`, `army_test`, `hunt_test`, `rival_test`, `space_test`, `encounter_test`, `horror_test`).
  - Cartridge-driven headless tests (`play_test`, `trip_test`) verifying eating, growth, combat, escape velocity across planet sizes, defeat recovery, and round trips. `horror_fight_test` plays every vast horror from start to finish, and escapes from each phase.
  - Deterministic replay smoke test (`smoke_test`) running twice and asserting byte-identical PNG screenshots and DRON state dumps.
- **Core invariants:**
  - Full great-circle laps (equatorial, polar, diagonal) return to starting point and heading within tolerance.
  - Free-jump apex agrees with gravitational energy conservation and matches `height-to-leave = R / 8`.
  - Identical seeds produce identical terrain, moons, asteroids, and space encounters.
  - Defeat never drops a stage; encounters are always outrunnable at boost speed; imported creature codes are validated before use.
