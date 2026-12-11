"""Make the PSG reference fixture.

usage: python3 -I test/psg/fixture.py OPENMSX MACHINE_XML ROM_DIR WORK_DIR

OPENMSX is the openMSX 21.0 binary, MACHINE_XML its C-BIOS_MSX2+.xml (whose
PSG is a YM2149), ROM_DIR the directory holding the C-BIOS ROMs it names.
The script writes events.txt (the stimulus) and openmsx.txt (what openMSX
plays for it) next to itself; WORK_DIR keeps the recordings.

openMSX records each PSG channel at 223722 Hz, one sample per PSG tick
(3579545 / 16), the tick lib/psg.ml counts. The stimulus writes PSG
registers at tick times, from 0.5 s on, after C-BIOS has set the PSG up.
For each channel and each window of 4000 ticks, openmsx.txt keeps the
mean, the RMS around the mean, and how often the signal rises through the
mean. The RMS and the count are the loudness and the pitch of a tone, which
do not depend on the phase it started at; the mean is the level of a
channel that holds its volume."""
import math
import os
import re
import subprocess
import sys
import wave

TICK_HZ = 3579545 / 16
START = 112000  # ticks: about 0.5 s, after C-BIOS's PSG set-up
GAP = 2
WINDOW = 4000


def stimulus():
    ev = []
    t = START

    def w(reg, val):
        s = max(t, ev[-1][0] + GAP) if ev else t
        ev.append((s, reg, val))

    def wait(n):
        nonlocal t
        t += n

    def regs(values):
        for r, v in enumerate(values):
            w(r, v)

    # every register, channel A sounding, B and C silent
    regs([0, 0, 0, 0, 0, 0, 0, 0xbe, 0, 0, 0, 0, 0, 0])
    # pitch: channel A at several periods, volume 15
    w(8, 15)
    for tp in [1000, 254, 100, 25, 4095, 7, 1]:
        w(0, tp & 0xff)
        w(1, tp >> 8)
        wait(24000)
    # volume: 15 down to 1 on a tone of period 100
    w(0, 100)
    w(1, 0)
    for v in range(15, 0, -1):
        w(8, v)
        wait(12000)
    w(8, 0)
    wait(8000)
    # channels B and C read their own period and volume registers
    w(7, 0xb9)
    w(2, 77)
    w(9, 12)
    w(4, 200)
    w(5, 1)
    w(10, 9)
    wait(24000)
    w(9, 0)
    w(10, 0)
    # noise alone on channel A, then noise and tone together
    w(7, 0xb7)
    w(8, 15)
    for np_ in [1, 8, 31]:
        w(6, np_)
        wait(24000)
    w(7, 0xb6)
    w(0, 40)
    w(1, 0)
    w(6, 4)
    wait(24000)
    # each envelope shape, a ramp of 512 ticks. R#7 = BF turns channel A's
    # tone and noise off, so it holds its volume and plays the envelope
    w(7, 0xbf)
    w(8, 0x10)
    w(11, 16)
    w(12, 0)
    for shape in range(16):
        w(13, shape)
        wait(2048)
    # a slow envelope: a ramp of 12800 ticks
    w(11, 0x90)
    w(12, 1)
    for shape in [8, 10, 13]:
        w(13, shape)
        wait(48000)
    # the slow triangle on a tone of period 60
    w(7, 0xbe)
    w(0, 60)
    w(1, 0)
    w(13, 14)
    wait(48000)
    w(8, 0)
    wait(8000)
    return ev, t


def record(openmsx, machine_xml, rom_dir, work, ev, end):
    home = os.path.join(work, 'home')
    machines = os.path.join(home, 'share', 'machines')
    os.makedirs(machines, exist_ok=True)
    xml = open(machine_xml).read()
    if xml.count('<PSG id="PSG">') != 1:
        sys.exit(f'{machine_xml}: expected one <PSG id="PSG">')
    xml = re.sub(r'<filename>([^/<]+)</filename>',
                 lambda m: f'<filename>{os.path.abspath(rom_dir)}/{m.group(1)}</filename>', xml)
    open(os.path.join(machines, 'C-BIOS_MSX2+_psg.xml'), 'w').write(xml)
    rec = os.path.join(work, 'rec')
    os.makedirs(rec, exist_ok=True)
    lines = ['set save_settings_on_exit false', 'set mute on', 'set master_volume 0',
             'set throttle off', 'set renderer none',
             'after time %.9f {' % (START / TICK_HZ)]
    lines += [f'  set PSG_ch{i}_record "{rec}/ch{i}.wav"' for i in range(1, 4)]
    lines.append('}')
    # the register a quarter tick in, the data half a tick later
    for s, r, v in ev:
        lines.append('after time %.9f {debug write ioports 0xa0 %d}' % ((s + 0.25) / TICK_HZ, r))
        lines.append('after time %.9f {debug write ioports 0xa1 %d}' % ((s + 0.75) / TICK_HZ, v))
    lines.append('after time %.9f {' % ((end + 0.5) / TICK_HZ + 0.01))
    lines += [f'  set PSG_ch{i}_record ""' for i in range(1, 4)]
    lines += ['  exit', '}']
    script = os.path.join(work, 'run.tcl')
    open(script, 'w').write('\n'.join(lines) + '\n')
    settings = os.path.join(work, 'settings.xml')
    open(settings, 'w').write(
        "<!DOCTYPE settings SYSTEM 'settings.dtd'>\n<settings><settings>\n"
        '<setting id="mute">true</setting>\n<setting id="master_volume">0</setting>\n'
        '<setting id="throttle">off</setting>\n</settings></settings>\n')
    env = dict(os.environ, OPENMSX_HOME=home)
    r = subprocess.run([openmsx, '-setting', settings, '-machine', 'C-BIOS_MSX2+_psg',
                        '-script', script],
                       env=env, capture_output=True, text=True, timeout=900)
    open(os.path.join(work, 'openmsx.log'), 'w').write(r.stdout + r.stderr)
    if r.returncode != 0:
        sys.exit(f'openMSX exited with {r.returncode}; see {work}/openmsx.log')
    return rec


def channel(path):
    with wave.open(path) as f:
        if f.getsampwidth() != 2 or f.getnchannels() != 1 or f.getframerate() != round(TICK_HZ):
            sys.exit(f'{path}: expected 16-bit mono at {round(TICK_HZ)} Hz')
        data = f.readframes(f.getnframes())
    return [int.from_bytes(data[i:i + 2], 'little', signed=True) for i in range(0, len(data), 2)]


def measure(x, windows):
    means, rms, zc = [], [], []
    for k in range(windows):
        seg = x[k * WINDOW:(k + 1) * WINDOW]
        mean = sum(seg) / WINDOW
        means.append(round(mean, 1))
        rms.append(round(math.sqrt(sum((v - mean) ** 2 for v in seg) / WINDOW), 1))
        zc.append(sum(1 for a, b in zip(seg, seg[1:]) if a <= mean < b))
    return means, rms, zc


def main():
    openmsx, machine_xml, rom_dir, work = sys.argv[1:5]
    here = os.path.dirname(os.path.abspath(__file__))
    ev, end = stimulus()
    with open(os.path.join(here, 'events.txt'), 'w') as f:
        for s, r, v in ev:
            f.write(f'{s} {r} {v}\n')
        f.write(f'end {end}\n')
    rec = record(openmsx, machine_xml, rom_dir, work, ev, end)
    chans = [channel(os.path.join(rec, f'ch{i}.wav')) for i in range(1, 4)]
    windows = min(min(len(c) for c in chans), end - START) // WINDOW
    with open(os.path.join(here, 'openmsx.txt'), 'w') as f:
        f.write('# openMSX 21.0, C-BIOS_MSX2+ PSG (YM2149), for events.txt; made by fixture.py\n')
        f.write(f'first {START} window {WINDOW} windows {windows}\n')
        for c, x in enumerate(chans):
            means, rms, zc = measure(x, windows)
            f.write(f'mean {c} ' + ' '.join(map(str, means)) + '\n')
            f.write(f'rms {c} ' + ' '.join(map(str, rms)) + '\n')
            f.write(f'zc {c} ' + ' '.join(map(str, zc)) + '\n')
    print(len(ev), 'writes,', end - START, 'ticks,', windows, 'windows')


main()
