# Kaiju (prototype)

A small prototype for the kaiju game described in [#4](https://github.com/exokomodo/arcade/issues/4). It exists to answer two questions: does walking around a round planet feel good from a tilted overhead camera, and does growing feel like growing? The name and the numbers are placeholders.

```bash
bazel run -c opt //kaiju
```

Pass `-- --seed 3` for a different planet. The default build works too, but runs slower.

| Key | Action |
| --- | --- |
| `W` `A` `S` `D` | Walk, relative to the screen |
| `Shift` | Run |
| `Q` / `R` | Turn the view |
| `Space` | Jump. A tap is a hop; hold for up to a second to jump higher |
| Click or `F` | Attack: claw, claw, tail spin. In the air, slam down |
| Right click or `E` | Breathe fire/frost/plasma/acid while the gauge lasts. Let go to recharge |
| `C` or `Tab` | Open the kaiju editor (shape, parts, paint, presets) |
| `-` / `+` | Shrink or grow, for testing. `[` and `]` work too |
| `M` | Mute |

Walk into anything shorter than about three quarters of your height to eat it and grow. Taller things block you until you knock them down to size. Eating is digested over time, so growth has a top speed. Wrecking towns raises an alert that brings tanks, then helicopters and jets as you grow; arrows at the screen edge show where they are. Shells take about a second to land, so keep moving. Eating or staying out of trouble restores health. If you're beaten, you wake at the egg having lost some growth, but never a stage.

Once you reach 25 m, one rival kaiju roams the planet; the purple arrow points to it. It leaves you alone until you come close or hurt it. The ground lights up red where it is about to strike: jump over claws and tail, and step out of its fire. Beat it and walk over it to devour it, which heals you and makes you about a quarter taller. The next one turns up a couple of minutes later.

Jump on top of a building or rock to stand on it; walk off the edge to drop. Eaten things grow back after a minute.

## Kaiju Editor

Press `C` or `Tab` on the ground to open the turntable editor (`Esc`, `C`, or `Tab` closes it, `Z` undoes). Shape your body proportions (`Bulk`, `Legs`, `Tail`, `Jaw`), equip stage-gated parts across six slots (`Head`, `Arms`, `Back`, `Tail`, `Breath`, `Legs`) within a complexity budget (6 at Stage 1, 9 at Stage 2, 12 at Stage 3, 15 at Stage 4+), paint hide/belly/plates, pick presets, randomize, and preview attacks live. Parts change how the kaiju plays, including `Glide Wings` (hold `Space` in midair to glide), `Scythes` (longer claw reach), `Carapace` / `Armor Crest` (damage reduction), and alternate breath elements (`Frost` slows rivals and lasts longer, `Plasma` hits harder and refills faster, `Acid` is wider and keeps more food).

## Space

A full jump beats escape velocity once you're tall enough, and carries you to the next planet. Bigger planets pull harder, so they take a bigger kaiju to leave; the top left of the screen says how big. Houses and trees are the same size everywhere, so a bigger planet just has more of them. The third planet leads back to the first, and each stays as you left it.

| Planet | Radius | Height needed to leave |
| --- | --- | --- |
| Home | 2 km | 250 m |
| Ember | 4 km | 1,000 m |
| Frost | 6 km | 2,250 m |

A trip takes a little over a minute, and the gold arrow shows the way.

| Key | Action in space |
| --- | --- |
| `W` `A` `S` `D` | Steer, speed up, and brake |
| `Shift` | Boost |
| `Space` | Dodge. Nothing hits you while you do |
| Click or `F`, right click or `E` | Attack and breathe fire, as on the ground |

Eat the golden pebbles, smash the brown rocks, and dodge the big gray ones, which nothing breaks. You land hard, so steer onto something worth crushing. If you're beaten on the way, you wake up on the planet you left, with the usual loss of growth.

## Code

- [`lib/kaiju/sphere.sld`](lib/kaiju/sphere.sld): the current planet's size and gravity, walking on a sphere, jumping, and the camera.
- [`lib/kaiju/world.sld`](lib/kaiju/world.sld): the seeded planet, its terrain, and everything standing on it.
- [`lib/kaiju/attack.sld`](lib/kaiju/attack.sld): the fire gauge, flames, reach, jump strength, and aiming.
- [`lib/kaiju/army.sld`](lib/kaiju/army.sld): growth limits, alert, units, and damage.
- [`lib/kaiju/rival.sld`](lib/kaiju/rival.sld): how the rival moves, picks attacks, and trades damage.
- [`lib/kaiju/space.sld`](lib/kaiju/space.sld): steering between planets, and the asteroid belt.
- [`lib/kaiju/build.sld`](lib/kaiju/build.sld): body proportions, part catalog, budgets, palettes, presets, and derived stats.
- [`main.scm`](main.scm): input, rules, editor UI, and drawing. The numbers worth tuning are at the top.

The sounds come from [`sounds/make_sounds.py`](sounds/make_sounds.py).

Test with `bazel test //kaiju/...`.
