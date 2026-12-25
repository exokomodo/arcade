"""Generates the prototype's sounds: python3 sounds/make_sounds.py. Needs only the standard library."""

import math
import random
import struct
import wave
from pathlib import Path

RATE = 44100


def envelope(t, length, attack, decay):
    """Fast rise, exponential fall, and a fade to true zero so nothing clicks."""
    return min(1.0, t / attack) * math.exp(-t / decay) * min(1.0, (length - t) / 0.03)


def thump(length, start_hz, end_hz, decay, drive=2.0):
    """A falling sine. The drive adds overtones, so small speakers can play it too."""
    out, phase = [], 0.0
    for i in range(int(length * RATE)):
        t = i / RATE
        phase += 2 * math.pi * (end_hz + (start_hz - end_hz) * math.exp(-t / 0.05)) / RATE
        out.append(math.tanh(drive * math.sin(phase)) * envelope(t, length, 0.004, decay))
    return out


def rumble(rng, length, start_hz, end_hz, decay, attack=0.004):
    """Noise through a two-pole low-pass filter whose cutoff slides from start to end."""
    out, a, b = [], 0.0, 0.0
    for i in range(int(length * RATE)):
        t = i / RATE
        k = 1 - math.exp(-2 * math.pi * (start_hz + (end_hz - start_hz) * t / length) / RATE)
        a += k * (rng.uniform(-1, 1) - a)
        b += k * (a - b)
        out.append(b * envelope(t, length, attack, decay))
    return normalize(out)


def debris(rng, length, count, low_hz, high_hz):
    """Scattered knocks that thin out and get quieter, like rubble settling."""
    out = [0.0] * int(length * RATE)
    for _ in range(count):
        at, hz = (rng.random() ** 1.8) * (length - 0.1), rng.uniform(low_hz, high_hz)
        level = rng.uniform(0.3, 1.0) * (1 - at / length)
        for i in range(int(0.08 * RATE)):
            t = i / RATE
            out[int(at * RATE) + i] += level * math.sin(2 * math.pi * hz * t) * envelope(t, 0.08, 0.002, 0.014)
    return normalize(out)


def normalize(samples, peak=1.0):
    top = max(abs(s) for s in samples)
    return [s * peak / top for s in samples]


def mix(*layers):
    out = [0.0] * max(len(samples) for samples, _ in layers)
    for samples, level in layers:
        for i, s in enumerate(samples):
            out[i] += s * level
    return normalize(out, 0.8)


def save(name, samples):
    with wave.open(str(Path(__file__).parent / f"{name}.wav"), "wb") as f:
        f.setnchannels(1)
        f.setsampwidth(2)
        f.setframerate(RATE)
        f.writeframes(b"".join(struct.pack("<h", int(s * 32767)) for s in samples))


def main():
    rng = random.Random(4)
    save("step", mix((thump(0.28, 95, 48, 0.06), 1.0), (rumble(rng, 0.28, 500, 150, 0.05), 0.35)))
    save("eat", mix((thump(0.24, 170, 80, 0.045), 0.8), (rumble(rng, 0.24, 1500, 300, 0.045), 0.6),
                    (debris(rng, 0.24, 5, 300, 800), 0.25)))
    save("smash", mix((thump(1.0, 110, 42, 0.16), 1.0), (rumble(rng, 1.0, 1100, 140, 0.24), 0.8),
                      (debris(rng, 1.0, 26, 180, 700), 0.35)))
    save("land", mix((thump(1.1, 85, 36, 0.24, 3.0), 1.0), (rumble(rng, 1.1, 500, 80, 0.28), 0.7)))
    save("jump", mix((rumble(rng, 0.55, 250, 1500, 0.22, attack=0.16), 1.0)))

    save("swing", mix((rumble(rng, 0.26, 2200, 500, 0.09, attack=0.05), 1.0)))
    save("shot", mix((thump(0.2, 260, 90, 0.035), 0.8), (rumble(rng, 0.2, 2600, 400, 0.035), 0.6)))
    save("boom", mix((thump(0.7, 130, 45, 0.12), 1.0), (rumble(rng, 0.7, 1800, 150, 0.16), 0.9)))
    save("fire", mix((rumble(rng, 0.5, 1300, 500, 0.2, attack=0.07), 1.0), (rumble(rng, 0.5, 160, 90, 0.25, attack=0.05), 0.8)))


if __name__ == "__main__":
    main()
