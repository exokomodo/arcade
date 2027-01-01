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


def lowpass(samples, cutoff_hz):
    """Two-pole low-pass filter to soften sharp transients."""
    out, a, b = [], 0.0, 0.0
    k = 1 - math.exp(-2 * math.pi * cutoff_hz / RATE)
    for s in samples:
        a += k * (s - a)
        b += k * (a - b)
        out.append(b)
    return normalize(out)


def bandpass_noise(rng, length, low_hz, high_hz, decay, attack=0.04):
    """Noise shaped between two two-pole low-pass cutoffs with a smooth envelope."""
    out = []
    la = lb = ha = hb = 0.0
    kl = 1 - math.exp(-2 * math.pi * low_hz / RATE)
    kh = 1 - math.exp(-2 * math.pi * high_hz / RATE)
    for i in range(int(length * RATE)):
        t = i / RATE
        x = rng.uniform(-1.0, 1.0)
        la += kl * (x - la)
        lb += kl * (la - lb)
        ha += kh * (x - ha)
        hb += kh * (ha - hb)
        out.append((hb - lb) * envelope(t, length, attack, decay))
    return normalize(out)


def roar_voice(length):
    """Deep resonant vocal growl with gentle vibrato and smooth fade-in/out."""
    out = []
    p1 = p2 = p3 = 0.0
    for i in range(int(length * RATE)):
        t = i / RATE
        vib = 1.0 + 0.03 * math.sin(2 * math.pi * 6.0 * t)
        f0 = (62.0 + 52.0 * math.exp(-t / 0.38)) * vib
        p1 += 2 * math.pi * f0 / RATE
        p2 += 2 * math.pi * (f0 * 2.01) / RATE
        p3 += 2 * math.pi * (f0 * 3.03) / RATE
        growl = 0.78 + 0.22 * math.sin(2 * math.pi * 23.0 * t)
        body = math.sin(p1) + 0.55 * math.sin(p2) + 0.25 * math.sin(p3)
        env = min(1.0, t / 0.14) * math.exp(-t / 0.62) * min(1.0, (length - t) / 0.14)
        out.append(math.tanh(1.5 * body) * growl * env)
    return normalize(out)


def frost_shimmer(rng, length):
    """Staggered crystalline sine chimes with gentle tremolo."""
    n = int(length * RATE)
    out = [0.0] * n
    freqs = [1180.0, 1480.0, 1760.0, 2090.0, 2480.0, 2860.0]
    for idx, hz in enumerate(freqs):
        start = int((0.02 + 0.035 * idx) * RATE)
        dur = max(0.18, length - start / RATE - 0.02)
        phase = rng.uniform(0.0, 2 * math.pi)
        wobble_hz = rng.uniform(5.0, 9.0)
        amp = 1.0 / (1.0 + 0.22 * idx)
        for j in range(int(dur * RATE)):
            pos = start + j
            if pos >= n:
                break
            t = j / RATE
            shimmer = 0.75 + 0.25 * math.sin(2 * math.pi * wobble_hz * t)
            env = min(1.0, t / 0.04) * math.exp(-t / 0.22) * min(1.0, (dur - t) / 0.06)
            out[pos] += amp * shimmer * math.sin(phase + 2 * math.pi * hz * t) * env
    return normalize(out)


def plasma_hum(length):
    """Warm resonant sci-fi hum with detuned fifth and octave."""
    out = []
    p1 = p2 = p3 = 0.0
    for i in range(int(length * RATE)):
        t = i / RATE
        f0 = 138.0 + 42.0 * (1.0 - math.exp(-t / 0.16)) * math.exp(-t / 0.55)
        p1 += 2 * math.pi * f0 / RATE
        p2 += 2 * math.pi * (f0 * 1.5 + 2.4) / RATE
        p3 += 2 * math.pi * (f0 * 2.0 - 3.1) / RATE
        pulse = 0.85 + 0.15 * math.sin(2 * math.pi * 11.0 * t)
        s = math.sin(p1) + 0.5 * math.sin(p2) + 0.28 * math.sin(p3)
        env = min(1.0, t / 0.08) * math.exp(-t / 0.42) * min(1.0, (length - t) / 0.09)
        out.append(math.tanh(1.25 * s) * pulse * env)
    return normalize(out)


def bubbles(rng, length, count):
    """Gentle rising-pitch liquid pops for acid sizzle."""
    n = int(length * RATE)
    out = [0.0] * n
    for _ in range(count):
        at = rng.uniform(0.02, length - 0.10)
        dur = rng.uniform(0.04, 0.075)
        hz0 = rng.uniform(260.0, 680.0)
        level = rng.uniform(0.35, 1.0)
        start = int(at * RATE)
        phase = 0.0
        steps = int(dur * RATE)
        for j in range(steps):
            pos = start + j
            if pos >= n:
                break
            u = j / steps
            hz = hz0 * (1.0 + 0.75 * u)
            phase += 2 * math.pi * hz / RATE
            env = math.sin(math.pi * u) * math.exp(-2.0 * u)
            out[pos] += level * math.sin(phase) * env
    return normalize(out)


def whoosh_sweep(rng, length):
    """Smooth arched air rush for glides and space dodges."""
    out = []
    la = lb = ha = hb = 0.0
    kl = 1 - math.exp(-2 * math.pi * 90.0 / RATE)
    n = int(length * RATE)
    for i in range(n):
        t = i / RATE
        u = i / n
        arch = math.sin(math.pi * u)
        hi_hz = 260.0 + 1350.0 * (arch ** 1.4)
        kh = 1 - math.exp(-2 * math.pi * hi_hz / RATE)
        x = rng.uniform(-1.0, 1.0)
        la += kl * (x - la)
        lb += kl * (la - lb)
        ha += kh * (x - ha)
        hb += kh * (ha - hb)
        env = (arch ** 1.2) * math.exp(-t / 0.45)
        out.append((hb - lb) * env)
    return normalize(out)


def ambient_loop(rng, length, low_hz, high_hz):
    """Band-passed noise that loops without a seam: the audio past the end fades into the start."""
    n, fade, warm_up = int(length * RATE), RATE, RATE // 2
    kl = 1 - math.exp(-2 * math.pi * low_hz / RATE)
    kh = 1 - math.exp(-2 * math.pi * high_hz / RATE)
    out = []
    la = lb = ha = hb = 0.0
    for _ in range(warm_up + n + fade):
        x = rng.uniform(-1.0, 1.0)
        la += kl * (x - la)
        lb += kl * (la - lb)
        ha += kh * (x - ha)
        hb += kh * (ha - hb)
        out.append(hb - lb)
    out = out[warm_up:]
    for i in range(fade):
        u = 0.5 * math.pi * i / fade
        out[i] = out[i] * math.sin(u) + out[n + i] * math.cos(u)
    return normalize(out[:n])


def swell(samples, cycles, depth):
    """Slow rise and fall. Whole cycles, so a loop still meets its start."""
    n = len(samples)
    return [s * (1 - depth * (0.5 + 0.5 * math.cos(2 * math.pi * cycles * i / n))) for i, s in enumerate(samples)]


def drone(length, hz):
    """A sine rounded to whole cycles, so it loops."""
    n = int(length * RATE)
    cycles = round(hz * length)
    return [math.sin(2 * math.pi * cycles * i / n) for i in range(n)]


def chime(length):
    """Two soft bells a fifth apart, the second a moment later."""
    out = []
    for i in range(int(length * RATE)):
        t = i / RATE
        s = 0.0
        for start, hz in ((0.0, 523.25), (0.16, 783.99)):
            u = t - start
            if u > 0:
                s += min(1.0, u / 0.006) * sum(
                    level * math.sin(2 * math.pi * hz * ratio * u) * math.exp(-u / decay)
                    for ratio, level, decay in ((1.0, 1.0, 0.40), (2.0, 0.35, 0.22), (2.76, 0.18, 0.12)))
        out.append(s * min(1.0, (length - t) / 0.05))
    return normalize(out)


def bone_snaps(rng, length, count, low_hz, high_hz):
    """Sharp irregular bone-crack snaps layered over a short window."""
    n = int(length * RATE)
    out = [0.0] * n
    for idx in range(count):
        at = (0.008 + 0.65 * (rng.random() ** 1.6)) * (length - 0.06)
        dur = rng.uniform(0.018, 0.042)
        hz = rng.uniform(low_hz, high_hz)
        level = rng.uniform(0.45, 1.0) * (1.0 - 0.45 * idx / max(1, count))
        start = int(at * RATE)
        phase = 0.0
        for j in range(int(dur * RATE)):
            pos = start + j
            if pos >= n:
                break
            t = j / RATE
            x = rng.uniform(-1.0, 1.0)
            phase += 2 * math.pi * (hz * math.exp(-t / 0.012)) / RATE
            snap = 0.65 * math.tanh(2.4 * math.sin(phase)) + 0.35 * x
            out[pos] += level * snap * envelope(t, dur, 0.001, 0.010)
    return normalize(out)


def wet_squelch(rng, length, drops, base_hz):
    """Thick wet liquid bursts and viscous droplets for gore impacts and tears."""
    n = int(length * RATE)
    out = [0.0] * n
    for _ in range(drops):
        at = (rng.random() ** 1.3) * (length - 0.07)
        dur = rng.uniform(0.025, 0.065)
        hz0 = rng.uniform(base_hz * 0.6, base_hz * 1.9)
        sweep_dir = rng.choice((-0.45, 0.55, 0.85))
        level = rng.uniform(0.35, 1.0) * (1.0 - 0.5 * at / length)
        start = int(at * RATE)
        phase = 0.0
        steps = int(dur * RATE)
        for j in range(steps):
            pos = start + j
            if pos >= n:
                break
            u = j / steps
            hz = max(70.0, hz0 * (1.0 + sweep_dir * u))
            phase += 2 * math.pi * hz / RATE
            env = math.sin(math.pi * u) * math.exp(-2.4 * u)
            out[pos] += level * math.tanh(1.6 * math.sin(phase)) * env
    return normalize(out)


def flesh_rip(rng, length):
    """Fibrous tearing noise sweep with rapid micro-ruptures."""
    n = int(length * RATE)
    out = []
    la = lb = ha = hb = 0.0
    for i in range(n):
        t = i / RATE
        u = i / n
        low_hz = 260.0 + 340.0 * u
        high_hz = 1100.0 + 2100.0 * math.sin(math.pi * min(1.0, u * 1.15))
        kl = 1 - math.exp(-2 * math.pi * low_hz / RATE)
        kh = 1 - math.exp(-2 * math.pi * high_hz / RATE)
        x = rng.uniform(-1.0, 1.0)
        la += kl * (x - la)
        lb += kl * (la - lb)
        ha += kh * (x - ha)
        hb += kh * (ha - hb)
        grain = 0.62 + 0.38 * math.sin(2 * math.pi * (34.0 + 22.0 * u) * t + 1.8 * math.sin(2 * math.pi * 7.0 * t))
        out.append((hb - lb) * grain * envelope(t, length, 0.012, 0.16))
    return normalize(out)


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

    rng_extra = random.Random(73)
    save("roar", mix((roar_voice(1.15), 1.0), (rumble(rng_extra, 1.15, 420, 120, 0.45, attack=0.12), 0.45),
                     (thump(1.15, 95, 44, 0.35, drive=1.5), 0.35)))
    save("frost", mix((bandpass_noise(rng_extra, 0.65, 900, 3200, 0.26, attack=0.06), 0.85),
                      (frost_shimmer(rng_extra, 0.65), 0.75), (rumble(rng_extra, 0.65, 1800, 900, 0.22, attack=0.07), 0.25)))
    save("plasma", mix((plasma_hum(0.70), 1.0), (rumble(rng_extra, 0.70, 520, 260, 0.28, attack=0.08), 0.25)))
    save("acid", mix((bubbles(rng_extra, 0.65, 18), 0.85), (bandpass_noise(rng_extra, 0.65, 750, 2300, 0.24, attack=0.05), 0.65),
                     (rumble(rng_extra, 0.65, 420, 170, 0.22, attack=0.05), 0.25)))
    save("asteroid", mix((thump(0.85, 88, 34, 0.18, drive=1.8), 1.0),
                         (rumble(rng_extra, 0.85, 620, 90, 0.26, attack=0.008), 0.85),
                         (lowpass(debris(rng_extra, 0.85, 22, 120, 420), 600), 0.55)))
    save("whoosh", mix((whoosh_sweep(rng_extra, 0.48), 1.0), (rumble(rng_extra, 0.48, 220, 480, 0.18, attack=0.14), 0.30)))
    save("chime", mix((chime(1.3), 1.0)))

    rng_ambient = random.Random(108)
    save("wind", mix((swell(ambient_loop(rng_ambient, 6.0, 140, 520), 1, 0.45), 1.0),
                     (swell(ambient_loop(rng_ambient, 6.0, 500, 1300), 2, 0.8), 0.35)))
    save("space_amb", mix((swell(ambient_loop(rng_ambient, 6.0, 35, 130), 1, 0.3), 1.0),
                          (swell(drone(6.0, 55), 1, 0.5), 0.3), (swell(drone(6.0, 82.5), 2, 0.6), 0.18)))

    rng_gore = random.Random(308)
    save("crunch", mix((thump(0.30, 165, 54, 0.055, drive=2.4), 0.90),
                       (bone_snaps(rng_gore, 0.30, 14, 520, 1850), 0.95),
                       (wet_squelch(rng_gore, 0.30, 16, 420), 0.65),
                       (rumble(rng_gore, 0.30, 1400, 220, 0.07, attack=0.003), 0.45)))
    save("tear", mix((flesh_rip(rng_gore, 0.34), 1.0),
                     (wet_squelch(rng_gore, 0.34, 20, 520), 0.70),
                     (bone_snaps(rng_gore, 0.34, 7, 680, 2100), 0.50),
                     (thump(0.34, 130, 58, 0.06, drive=1.6), 0.40)))
    save("splat", mix((thump(0.28, 145, 46, 0.05, drive=2.1), 1.0),
                      (wet_squelch(rng_gore, 0.28, 22, 360), 0.90),
                      (bandpass_noise(rng_gore, 0.28, 320, 1900, 0.055, attack=0.003), 0.55)))


if __name__ == "__main__":
    main()
