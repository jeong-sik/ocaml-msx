"""Make the Y8950 FM reference fixture.

usage: python3 -I test/y8950/fixture.py OPENMSX WORK_DIR

OPENMSX is the openMSX 21.0 binary. The script writes events.txt (the
stimulus) and openmsx.txt (what openMSX plays for it) next to itself;
WORK_DIR keeps the recordings.

The stimulus writes Y8950 registers at chip-sample times (49716 Hz) through
ports 0xC0/0xC1. openMSX runs it on C-BIOS_MSX2+ with its ROM-less "audio"
extension (a Y8950, no BIOS) and records the 14 FM channels from 0.02 s.
Muted, unthrottled, no renderer. For each channel and each 2000-sample
window, openmsx.txt keeps the RMS and how often the signal rises through
its mean: the loudness and the pitch, which do not depend on the start
phase of a note or on the sign of the output.

Writes are 4 samples apart. The address goes a quarter sample after the tick
and the data half a sample later."""
import math
import os
import subprocess
import sys
import wave

RATE = 49716  # 3579545 / 72
GAP = 4
WINDOW = 2000
RECORD_FROM = 0.02  # s
DEVICE = 'Generic MSX-Audio'
CHANNELS = 14
# openMSX channel n (1-14) is our output OUT_OF_CHANNEL[n - 1]: the nine
# melody channels, then bass drum, snare drum, top cymbal, hi-hat, tom-tom
# (Y8950::generateChannels).
OUT_OF_CHANNEL = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 11, 13, 10, 12]

# operator register offsets of channel ch: modulator, carrier
def ops(ch):
    m = (ch // 3) * 8 + ch % 3
    return m, m + 3


def stimulus():
    ev = []
    t = 2000

    def w(reg, val):
        s = max(t, ev[-1][0] + GAP) if ev else t
        ev.append((s, reg, val))

    def wait(n):
        nonlocal t
        t += n

    def voice(ch, mod, car, fb_conn):
        """mod/car: (20h, 40h, 60h, 80h) values"""
        m, c = ops(ch)
        for base, v in zip((0x20, 0x40, 0x60, 0x80), mod):
            w(base + m, v)
        for base, v in zip((0x20, 0x40, 0x60, 0x80), car):
            w(base + c, v)
        w(0xC0 + ch, fb_conn)

    def note(ch, fnum, block, on):
        w(0xA0 + ch, fnum & 0xff)
        w(0xB0 + ch, (0x20 if on else 0) | (block << 2) | (fnum >> 8))

    silent = (0x00, 0x3f, 0xff, 0xff)
    hold, rest = 12000, 6000
    # a lone carrier (additive, modulator silent) on each channel: pitch,
    # attack, decay to a sustain level, release
    fnums = [0x157, 0x181, 0x1b0, 0x1ca, 0x202, 0x241, 0x287, 0x2b0, 0x32e]
    for ch in range(9):
        voice(ch, silent, (0x21 + (ch % 2) * 0x10 + ch % 3, ch * 3, 0xf2 - ch * 0x10, 0x24 + ch), 0x01)
        note(ch, fnums[ch], 2 + ch % 5, True)
        wait(hold)
        note(ch, fnums[ch], 2 + ch % 5, False)
        wait(rest)
    # FM: modulator into carrier, feedback 0, 3, 7
    for fb in (0, 3, 7):
        voice(0, (0x21, 0x10, 0xf0, 0x07), (0x21, 0x00, 0xf2, 0x05), fb << 1)
        note(0, 0x240, 4, True)
        wait(hold)
        note(0, 0x240, 4, False)
        wait(rest)
    # a percussive carrier (EG-TYP 0) decays through its sustain
    voice(1, silent, (0x01, 0x00, 0xf4, 0x45), 0x01)
    note(1, 0x200, 4, True)
    wait(hold * 2)
    note(1, 0x200, 4, False)
    wait(rest)
    # key scaling of level at block 7, KSL 1..3
    for ksl in (1, 2, 3):
        voice(2, silent, (0x21, ksl << 6, 0xf0, 0x0f), 0x01)
        note(2, 0x3c0, 6, True)
        wait(6000)
        note(2, 0x3c0, 6, False)
        wait(3000)
    # vibrato and tremolo, deep and shallow
    for bd, mode in ((0x00, 0x60), (0xc0, 0x60), (0x00, 0xa0), (0xc0, 0xa0)):
        w(0xBD, bd)
        voice(3, silent, (mode | 0x01, 0x00, 0xf0, 0x0f), 0x01)
        note(3, 0x300, 5, True)
        wait(hold * 2)
        note(3, 0x300, 5, False)
        wait(rest)
    w(0xBD, 0x00)
    # MULT 0, 1, 5, 10, 15
    for mult in (0, 1, 5, 10, 15):
        voice(4, silent, (0x20 | mult, 0x00, 0xf0, 0x0f), 0x01)
        note(4, 0x180, 3, True)
        wait(6000)
        note(4, 0x180, 3, False)
        wait(3000)
    # two channels at once
    voice(5, silent, (0x21, 0x00, 0xf0, 0x0f), 0x01)
    voice(6, (0x21, 0x18, 0xf0, 0x0f), (0x21, 0x00, 0xf0, 0x0f), 0x02)
    note(5, 0x2a0, 4, True)
    note(6, 0x1c0, 4, True)
    wait(hold)
    note(5, 0x2a0, 4, False)
    note(6, 0x1c0, 4, False)
    wait(rest)
    # rhythm mode: each drum, all five, two pairs
    voice(6, (0x01, 0x00, 0xf8, 0x46), (0x01, 0x00, 0xf6, 0x45), 0x08)
    voice(7, (0x01, 0x00, 0xf8, 0x56), (0x01, 0x00, 0xf7, 0x56), 0x00)
    voice(8, (0x05, 0x00, 0xf8, 0x56), (0x01, 0x00, 0xf5, 0x55), 0x00)
    note(6, 0x200, 2, False)
    note(7, 0x150, 2, False)
    note(8, 0x1c0, 2, False)
    w(0xBD, 0x20)
    wait(500)
    for bits in [0x10, 0x08, 0x04, 0x02, 0x01, 0x1f, 0x11, 0x0a]:
        w(0xBD, 0x20 | bits)
        wait(6000)
        w(0xBD, 0x20)
        wait(3000)
    w(0xBD, 0x00)
    # melody on channel 6 again
    voice(6, silent, (0x21, 0x00, 0xf0, 0x0f), 0x01)
    note(6, 0x220, 4, True)
    wait(hold)
    note(6, 0x220, 4, False)
    wait(rest)
    return ev, t + 2000


def record(openmsx, work, ev, end):
    home = os.path.join(work, 'home')
    os.makedirs(home, exist_ok=True)
    rec = os.path.join(work, 'rec')
    os.makedirs(rec, exist_ok=True)
    lines = ['set save_settings_on_exit false', 'set mute on', 'set master_volume 0',
             'set throttle off', 'set renderer none',
             'after time %.9f {' % RECORD_FROM]
    lines += [f'  set "::{DEVICE}_ch{i}_record" "{rec}/ch{i}.wav"' for i in range(1, CHANNELS + 1)]
    lines.append('}')
    for s, r, v in ev:
        lines.append('after time %.9f {debug write ioports 0xc0 %d}' % ((s + 0.25) / RATE, r))
        lines.append('after time %.9f {debug write ioports 0xc1 %d}' % ((s + 0.75) / RATE, v))
    lines.append('after time %.9f {' % ((end + 0.5) / RATE + 0.01))
    lines += [f'  set "::{DEVICE}_ch{i}_record" ""' for i in range(1, CHANNELS + 1)]
    lines += ['  exit', '}']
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
    return rec


def channel(path):
    with wave.open(path) as f:
        if f.getsampwidth() != 2 or f.getnchannels() != 1 or f.getframerate() != RATE:
            sys.exit(f'{path}: expected 16-bit mono at {RATE} Hz')
        data = f.readframes(f.getnframes())
    return [int.from_bytes(data[i:i + 2], 'little', signed=True) for i in range(0, len(data), 2)]


def measure(x, windows):
    rms, zc = [], []
    for k in range(windows):
        seg = x[k * WINDOW:(k + 1) * WINDOW]
        if len(seg) < WINDOW:
            seg = seg + [0] * (WINDOW - len(seg))
        rms.append(round(math.sqrt(sum(v * v for v in seg) / WINDOW)))
        mean = sum(seg) / WINDOW
        zc.append(sum(1 for a, b in zip(seg, seg[1:]) if a <= mean < b))
    return rms, zc


def main():
    openmsx, work = sys.argv[1:3]
    here = os.path.dirname(os.path.abspath(__file__))
    ev, end = stimulus()
    with open(os.path.join(here, 'events.txt'), 'w') as f:
        for s, r, v in ev:
            f.write(f'{s} {r} {v}\n')
        f.write(f'end {end}\n')
    rec = record(openmsx, work, ev, end)
    # openMSX writes no file for a channel that never sounded
    paths = [os.path.join(rec, f'ch{i}.wav') for i in range(1, CHANNELS + 1)]
    chans = [channel(p) if os.path.exists(p) else [] for p in paths]
    first = round(RECORD_FROM * RATE)
    windows = (end - first) // WINDOW
    rows = {OUT_OF_CHANNEL[n]: measure(x, windows) for n, x in enumerate(chans)}
    with open(os.path.join(here, 'openmsx.txt'), 'w') as f:
        f.write('# openMSX 21.0 Y8950 ("audio" extension), for events.txt; made by fixture.py\n')
        f.write(f'first {first} window {WINDOW} windows {windows}\n')
        for out in range(CHANNELS):
            rms, zc = rows[out]
            f.write(f'rms {out} ' + ' '.join(map(str, rms)) + '\n')
            f.write(f'zc {out} ' + ' '.join(map(str, zc)) + '\n')
    print(len(ev), 'writes,', end, 'samples,', windows, 'windows')


main()
