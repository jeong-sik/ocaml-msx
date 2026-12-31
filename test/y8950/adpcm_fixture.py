"""Make the Y8950 ADPCM reference fixture.

usage: python3 -I test/y8950/adpcm_fixture.py OPENMSX WORK_DIR

OPENMSX is the openMSX 21.0 binary. The script writes adpcm_events.txt (the
stimulus) and adpcm_openmsx.txt (what openMSX plays for it) next to
itself; WORK_DIR keeps the recording.

The stimulus fills the sample memory through register 0Fh: 512 bytes of
pseudo-random nibbles, whose step size mostly sits at its top, then a
decaying sine and a square wave encoded nibble by nibble against the
decoder's formula, whose step size moves through its range with every
nibble. It plays each once, plays the first 128
bytes on repeat while the envelope and DELTA-N change, plays bytes the CPU
writes, and plays with SP-OFF set. Writes go through ports
0xC0/0xC1 at chip-sample times (49716 Hz), as fixture.py has them. openMSX
runs it on C-BIOS_MSX2+ with its ROM-less "audio" extension and records the
ADPCM channel (its 15th). adpcm_openmsx.txt keeps that channel's samples
over 16, the scale openMSX records a channel at: the unit's own output.
The first recorded sample is the first chip sample after RECORD_FROM.
"""
import math
import os
import subprocess
import sys
import wave

RATE = 49716  # 3579545 / 72
GAP = 4
RECORD_FROM = 0.02  # s
DEVICE = 'Generic MSX-Audio'
ADPCM_CHANNEL = 15
SCALE = 16


F1 = [1, 3, 5, 7, 9, 11, 13, 15, -1, -3, -5, -7, -9, -11, -13, -15]
F2 = [57, 57, 57, 57, 77, 102, 128, 153] * 2


def tdiv(a, b):
    # C's division, toward zero
    q = abs(a) // b
    return q if a >= 0 else -q


def encode(targets):
    # each nibble the one whose decoded level comes nearest the target
    level, diff, out = 0, 127, []
    for want in targets:
        best = None
        for n in range(16):
            v = max(-32768, min(32767, level + tdiv(diff * F1[n], 8)))
            if best is None or abs(v - want) < abs(best[1] - want):
                best = (n, v)
        n, level = best
        diff = max(127, min(0x6000, tdiv(diff * F2[n], 64)))
        out.append(n)
    return bytes((out[i] << 4) | out[i + 1] for i in range(0, len(out), 2))


def waves():
    def level(k):
        if k < 512:
            return round(12000 * math.exp(-k / 400) * math.sin(2 * math.pi * k / 37))
        return 6000 if (k // 40) % 2 == 0 else -6000
    return encode([level(k) for k in range(1024)])


def stimulus():
    ev = []
    t = 2000

    def w(reg, val, gap=GAP):
        s = max(t, ev[-1][0] + gap) if ev else t
        ev.append((s, reg, val))

    def wait(n):
        nonlocal t
        t = max(t, ev[-1][0]) + n

    def delta(d):
        w(0x10, d & 0xff)
        w(0x11, d >> 8)

    def stop_at(units):
        # stop names the last nibble of 4-byte unit [units - 1]
        w(0x0B, (units - 1) & 0xff)
        w(0x0C, (units - 1) >> 8)

    # fill 512 bytes from 0 with a pseudo-random sequence, then the waves
    w(0x08, 0x00)
    w(0x07, 0x01)
    w(0x07, 0x60)
    w(0x09, 0x00)
    w(0x0A, 0x00)
    stop_at(256)
    x = 0x5A
    for _ in range(512):
        x = (x * 109 + 89) & 0xff
        w(0x0F, x)
    for b in waves():
        w(0x0F, b)
    w(0x07, 0x00)
    wait(200)
    # play the first 512 bytes once
    stop_at(128)
    delta(0x3000)
    w(0x12, 0xff)
    w(0x07, 0xA0)
    wait(6000)
    w(0x07, 0x00)
    wait(200)
    # the waves once, from byte 512
    w(0x09, 128)
    w(0x0A, 0)
    stop_at(256)
    delta(0x6000)
    w(0x07, 0xA0)
    wait(3000)
    w(0x07, 0x00)
    wait(200)
    w(0x09, 0)
    w(0x0A, 0)
    # the first 128 bytes on repeat; envelope and DELTA-N change while it plays
    stop_at(32)
    delta(0xA000)
    w(0x12, 0x80)
    w(0x07, 0xB0)
    wait(1500)
    w(0x12, 0x40)
    wait(700)
    delta(0x5000)
    wait(800)
    w(0x07, 0x00)
    wait(200)
    # bytes from the CPU, one every 32 samples at DELTA-N 0x1000
    delta(0x1000)
    w(0x12, 0xff)
    w(0x07, 0x80)
    y = 0x33
    for _ in range(64):
        y = (y * 73 + 41) & 0xff
        w(0x0F, y, gap=32)
    wait(100)
    w(0x07, 0x00)
    wait(200)
    # SP-OFF: plays, outputs nothing
    stop_at(128)
    delta(0x4000)
    w(0x07, 0xA8)
    wait(1000)
    w(0x07, 0x00)
    wait(200)
    return ev, t + 500


def record(openmsx, work, ev, end):
    home = os.path.join(work, 'home')
    os.makedirs(home, exist_ok=True)
    rec = os.path.join(work, 'rec')
    os.makedirs(rec, exist_ok=True)
    var = f'::{DEVICE}_ch{ADPCM_CHANNEL}_record'
    lines = ['set save_settings_on_exit false', 'set mute on', 'set master_volume 0',
             'set throttle off', 'set renderer none',
             'after time %.9f {' % RECORD_FROM,
             f'  set "{var}" "{rec}/ch{ADPCM_CHANNEL}.wav"', '}']
    for s, r, v in ev:
        lines.append('after time %.9f {debug write ioports 0xc0 %d}' % ((s + 0.25) / RATE, r))
        lines.append('after time %.9f {debug write ioports 0xc1 %d}' % ((s + 0.75) / RATE, v))
    lines.append('after time %.9f {' % ((end + 0.5) / RATE + 0.01))
    lines += [f'  set "{var}" ""', '  exit', '}']
    script = os.path.join(work, 'run.tcl')
    open(script, 'w').write('\n'.join(lines) + '\n')
    settings = os.path.join(work, 'settings.xml')
    open(settings, 'w').write(
        "<!DOCTYPE settings SYSTEM 'settings.dtd'>\n<settings><settings>\n"
        '<setting id="mute">true</setting>\n<setting id="master_volume">0</setting>\n'
        '<setting id="throttle">off</setting>\n</settings></settings>\n')
    env = dict(os.environ, OPENMSX_HOME=home)
    r = subprocess.run([openmsx, '-setting', settings, '-machine', 'C-BIOS_MSX2+',
                        '-ext', 'audio', '-script', script],
                       env=env, capture_output=True, text=True, timeout=900)
    open(os.path.join(work, 'openmsx.log'), 'w').write(r.stdout + r.stderr)
    if r.returncode != 0:
        sys.exit(f'openMSX exited with {r.returncode}; see {work}/openmsx.log')
    return os.path.join(rec, f'ch{ADPCM_CHANNEL}.wav')


def channel(path):
    with wave.open(path) as f:
        if f.getsampwidth() != 2 or f.getnchannels() != 1 or f.getframerate() != RATE:
            sys.exit(f'{path}: expected 16-bit mono at {RATE} Hz')
        data = f.readframes(f.getnframes())
    return [int.from_bytes(data[i:i + 2], 'little', signed=True) for i in range(0, len(data), 2)]


def main():
    openmsx, work = sys.argv[1:3]
    here = os.path.dirname(os.path.abspath(__file__))
    ev, end = stimulus()
    with open(os.path.join(here, 'adpcm_events.txt'), 'w') as f:
        for s, r, v in ev:
            f.write(f'{s} {r} {v}\n')
        f.write(f'end {end}\n')
    x = channel(record(openmsx, work, ev, end))
    odd = [v for v in x if v % SCALE]
    if odd:
        sys.exit(f'{len(odd)} samples are not multiples of {SCALE}, e.g. {odd[:5]}')
    first = math.ceil(RECORD_FROM * RATE)
    with open(os.path.join(here, 'adpcm_openmsx.txt'), 'w') as f:
        f.write('# openMSX 21.0 Y8950 ADPCM ("audio" extension), for adpcm_events.txt;'
                ' made by adpcm_fixture.py\n')
        f.write(f'first {first} samples {len(x)}\n')
        # runs: "value count", one per line
        k = 0
        while k < len(x):
            j = k
            while j < len(x) and x[j] == x[k]:
                j += 1
            f.write(f'{x[k] // SCALE} {j - k}\n')
            k = j
    print(len(ev), 'writes,', end, 'samples,', len(x), 'recorded')


main()
