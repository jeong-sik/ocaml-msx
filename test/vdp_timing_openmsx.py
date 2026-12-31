"""Finds when the VDP changes its status on openMSX, for vdp_timing_openmsx_test.

    python3 test/vdp_timing_openmsx.py OPENMSX > test/vdp_timing_openmsx.txt

A Z80 program runs a list of trials. Each sets the registers, locks onto the VDP
to the cycle, and then reads a status register or writes another register at a
given line and cycle, or counts how long a status bit takes to come. The program
and what it read go to the text file; the test runs the same bytes on this
emulator. OPENMSX is the binary of openMSX 22.0 or later.
"""

import pathlib
import subprocess
import sys
import tempfile

ORIGIN, RESULTS, DONE = 0x4000, 0xC800, 0xC002
LINE = 228  # cycles
SCREEN_5 = [(0, 0x06), (1, 0x40), (2, 0x1F), (5, 0xEF), (6, 0x0F), (7, 0), (8, 0x0A), (9, 0),
            (11, 0), (15, 0), (18, 0), (19, 0), (23, 0)]
TEXT = [(0, 0x00), (1, 0x50)]


def word(n):
    return bytes([n & 0xFF, n >> 8])


# What follows takes the cycles in the comments, the wait of each M1 included.


def reg(r, v):  # LD A,v 8; OUT (99h),A 12; LD A,r 8; OUT (99h),A 12
    return bytes([0x3E, v, 0xD3, 0x99, 0x3E, 0x80 | r, 0xD3, 0x99])


def spend(cycles):
    """Code that takes 28 cycles or more. It changes A and B."""
    code = b""
    while cycles >= 14 + 3 + 28:
        turns = min(256, (cycles - 3 - 28) // 14)
        code += bytes([0x06, turns & 0xFF, 0x10, 0xFE])  # LD B,n 8; DJNZ 14 n - 5
        cycles -= 14 * turns + 3
    eights = next(n for n in range(5) if (cycles - 8 * n) % 5 == 0)
    return code + b"\x3e\x00" * eights + b"\x00" * ((cycles - 8 * eights) // 5)  # LD A,0; NOP


HR_RISES = {False: 214, True: 209}  # in text modes or not
IN_TO_PORT, OUT_TO_PORT = 9, 9  # from the start of the instruction to its access
FRAME_START = 220  # with 192 lines and 60 Hz, as the lines count from display line 0

routines = {}
code = bytearray(b"AB\0\0" + bytes(12))


def routine(name, body):
    routines[name] = ORIGIN + len(code)
    code.extend(body + b"\xc9")


def call(name):  # 18, and 11 for its RET
    return b"\xcd" + word(routines[name])


def lock():
    """Ends LOCKED cycles before display line 0, at the same cycle each time."""

    def test(mask, leave_if_set, turn):  # IN A,(99h) 12; AND mask 8; JR 8 or 13; JP 11
        nonlocal body
        start = ORIGIN + len(code) + len(body)
        rest = spend(turn - 12 - 8 - 8 - 11)
        body += bytes([0xDB, 0x99, 0xE6, mask, 0x20 if leave_if_set else 0x28, len(rest) + 3])
        body += rest + b"\xc3" + word(start)

    hr, vr = 0x20, 0x40
    body = reg(15, 2)
    body += bytes([0xDB, 0x99, 0xE6, hr, 0x28, 0xFA])  # until HR is 1
    body += bytes([0xDB, 0x99, 0xE6, hr, 0x20, 0xFA])  # until HR is 0
    # Each read is a cycle later in the line than the last, so the first to see
    # HR is at the cycle in which it rises.
    test(hr, True, LINE + 1)
    # From here on at a fixed place in the line: until VR rises, and falls.
    test(vr, True, LINE)
    test(vr, False, LINE)
    return body


def until(leave):
    """Counts turns of 61 cycles in DE until a bit of C is there, or for three
    frames, and keeps the count."""
    return (
        b"\x11\x00\x00"  # LD DE,0
        + bytes([0xDB, 0x99, 0xA1, leave, 6])  # IN A,(99h); AND C; JR
        + b"\x13\x7a\xfe\x0c\x38\xf5"  # INC DE; LD A,D; CP 12; JR C
        + b"\x73\x23\x72\x23"  # LD (HL),E; INC HL; LD (HL),D; INC HL
    )


routine("screen 5", b"".join(reg(r, v) for r, v in SCREEN_5))
routine("lock", lock())
# Locked in a whole frame, with the flags of S#0 and S#1 clear
FLAGS = reg(15, 0) + b"\xdb\x99" + reg(15, 1) + b"\xdb\x99"
routine("ready", call("lock") * 2 + FLAGS)
routine("until set", until(0x20))
routine("until clear", until(0x28))


def ready_at(text):
    leave = 12 + 8 + 13  # from a read to the next after it
    read = (HR_RISES[text] + 2 * leave) % LINE  # in the line in which VR falls
    return read - IN_TO_PORT + leave + 11 - LINE + 2 * (40 + 12) + 11


class Trial:
    """The code of a trial, step by step."""

    def __init__(self, registers, status):
        self.code = call("screen 5") + b"".join(reg(r, v) for r, v in registers)
        self.code += call("ready") + reg(15, status)
        self.now = ready_at((0, 0x00) in registers) + 40
        self.size = 0

    def at(self, line, cycle, step, to_access, cycles):
        start = line * LINE + cycle - to_access
        self.code += spend(start - self.now) + step
        self.now = start + cycles
        return self

    def keep(self, line, cycle):
        self.size += 1
        return self.at(line, cycle, b"\xdb\x99\x77\x23", IN_TO_PORT, 27)  # LD (HL),A; INC HL

    def hold(self, line, cycle):
        return self.at(line, cycle, b"\xdb\x99\x4f", IN_TO_PORT, 17)  # LD C,A

    def keep_change(self, line, cycle):
        """What has changed since [hold]"""
        self.size += 1
        return self.at(line, cycle, b"\xdb\x99\xa9\x77\x23", IN_TO_PORT, 32)  # XOR C

    def set(self, line, cycle, r, v):
        return self.at(line, cycle, reg(r, v), 28 + OUT_TO_PORT, 40)

    def until(self, bit, set=True, times=1):
        """What comes after this cannot be [at] a cycle."""
        self.size += 2 * times
        self.code += (bytes([0x0E, bit]) + call("until set" if set else "until clear")) * times
        self.now = None
        return self


trials = []


def add(name, bit, trial):
    trials.append((name, bit, trial))


def around(name, registers, status, bit, line, cycle):
    """One read in each frame, at the cycles before and after the bit changes."""
    for at in range(cycle - 2, cycle + 2):
        add(f"{name}, line {line} cycle {at}", bit, Trial(registers, status).keep(line, at))


def along(name, registers, status, bit, cycle):
    """A read in each line, a cycle later than in the one before."""
    trial = Trial(registers, status)
    for n in range(10):
        trial.keep(100 + n, cycle - 5 + n)
    add(f"{name}, from line 100 cycle {cycle - 5}", bit, trial)


for mode, registers in (("SCREEN 5", []), ("TEXT 1", TEXT)):
    text = registers == TEXT
    along(f"HR rises in {mode}", registers, 2, 0x20, HR_RISES[text])
    along(f"HR falls in {mode}", registers, 2, 0x20, 49 if text else 38)
    line_interrupt = [(0, 0x10 if text else 0x16), (19, 100)]
    around(f"FH in {mode}", registers + line_interrupt, 1, 0x01, 100, HR_RISES[text])
for lines, r9 in ((192, 0x00), (212, 0x80)):
    around(f"F of {lines} lines", [(9, r9)], 0, 0x80, lines, 34)
    around(f"VR rises after {lines} lines", [(9, r9)], 2, 0x40, lines, 34)
    around(f"VR falls before {lines} lines", [(9, r9)], 2, 0x40, 261, 34)

# The frames: where they start, by the field; and their pictures, by three F
# from a write on.
FRAMES = [("60 Hz, 192", 0x00, 262 - 42), ("60 Hz, 212", 0x80, 262 - 32),
          ("50 Hz, 192", 0x02, 313 - 69), ("50 Hz, 212", 0x82, 313 - 59)]
for name, r9, start in FRAMES:
    for at in range(-3, 3):
        trial = Trial([(9, r9)], 2).hold(10, 100).keep_change(start, at)
        add(f"{name} lines: the field, line {start} cycle {at}", 0x02, trial)
    # In the picture, below it, and on lines of the border above the next one:
    # before and after its line counter resets
    for line in (100, 200, start + 5, start + 20, start + 30):
        for r, v in [(9, r9 ^ 0x80), (9, r9 ^ 0x02)]:
            trial = Trial([(9, r9)], 0).set(line, 100, r, v).until(0x80, times=3)
            add(f"{name} lines: F after R#{r} = {v:02x} in line {line}", 0xFF, trial)
for line, cycle, v in [(100, 100, 0x80), (100, 100, 0x70), (FRAME_START + 7, 100, 0x70),
                       (FRAME_START + 8, 100, 0x70), (FRAME_START + 14, 100, 0x80),
                       (FRAME_START + 16, 100, 0x80), (FRAME_START + 22, 100, 0x80),
                       (FRAME_START + 23, 20, 0x80), (FRAME_START + 23, 28, 0x80)]:
    trial = Trial([], 0).set(line, cycle, 18, v).until(0x80, times=3)
    add(f"F after R#18 = {v:02x} in line {line} cycle {cycle}", 0xFF, trial)

# The line interrupt: the display line counter goes on in the borders.
IE1 = (0, 0x16)
for name, r9, matches in [("60 Hz, 192", 0x00, (0, 191, 192, 219, 220, 234, 235, 255)),
                          ("60 Hz, 212", 0x80, (211, 212, 244, 245)),
                          ("50 Hz, 192", 0x02, (243, 244, 255))]:
    for match in matches:
        trial = Trial([(9, r9), (19, match), IE1], 1).until(0x01, times=2)
        add(f"{name} lines: FH with R#19 = {match}", 0xFF, trial)
trial = Trial([(19, 10), (23, 20), IE1], 1).until(0x01, times=2)
add("FH with R#19 = 10 and R#23 = 20", 0xFF, trial)
trial = Trial([(19, 100)], 1).set(150, 100, *IE1).until(0x01, times=2)
add("FH with IE1 set below its line", 0xFF, trial)
for line in (80, 95):
    trial = Trial([(19, 100), IE1], 1).set(line, 100, 19, 90).until(0x01, times=2)
    add(f"FH with R#19 from 100 to 90 in line {line}", 0xFF, trial)

# The access slots, by the time a command takes: HMMV with the sprites on. When
# 192 lines come back below line 192, the display does not end.
HMMV = [(r, 0) for r in (36, 37, 38, 41, 43, 44, 45)] + [(39, 1), (40, 128), (42, 4), (8, 0x08)]
for name, r9, line in [("in the picture", 0x80, 100), ("in the border", 0x80, 220),
                       ("below line 192 after R#9 LN", 0x00, 215)]:
    trial = Trial(HMMV + [(9, 0x80)], 2).set(200 if line > 200 else 50, 100, 9, r9)
    add(f"HMMV {name}", 0xFF, trial.set(line, 100, 46, 0xC0).until(0x01, set=False))


def program():
    code[2:4] = word(ORIGIN + len(code))
    code.extend(b"\xf3\x31\x00\xf0\x21" + word(RESULTS))  # DI; LD SP,F000h; LD HL,results
    for _, _, trial in trials:
        code.extend(trial.code)
    end = ORIGIN + len(code) + 5
    code.extend(b"\x3e\x5a\x32" + word(DONE) + b"\xc3" + word(end))  # LD (done),5Ah; JP to itself
    assert len(code) <= 0x4000 and end == ORIGIN + len(code) - 3, len(code)
    return bytes(code)


TCL = """
set save_settings_on_exit false
set throttle off
set renderer none
proc look {} {
  if {[debug read memory %d] == 0x5A} {
    set f [open {%s} wb]
    puts -nonewline $f [debug read_block memory %d %d]
    close $f
    exit
  }
  after time 1 look
}
after time 5 look
after realtime 120 exit
"""


def main():
    code, size = program(), sum(trial.size for _, _, trial in trials)
    with tempfile.TemporaryDirectory() as folder:
        folder = pathlib.Path(folder)
        cart, script, result = folder / "cart.rom", folder / "look.tcl", folder / "result"
        cart.write_bytes(code.ljust(0x4000, b"\0"))
        script.write_text(TCL % (DONE, result, RESULTS, size))
        subprocess.run(
            [sys.argv[1], "-machine", "C-BIOS_MSX2", "-carta", cart, "-script", script],
            check=True, stdout=sys.stderr, timeout=300, env={"HOME": str(folder), "PATH": "/usr/bin:/bin"},
        )
        raw = result.read_bytes()
    version = subprocess.run([sys.argv[1], "--version"], capture_output=True, text=True).stdout
    print("#", version.splitlines()[0], "C-BIOS_MSX2, by vdp_timing_openmsx.py")
    print("program", code.hex())
    at = 0
    for name, bit, trial in trials:
        print(raw[at : at + trial.size].hex(), f"{bit:02x}", name)
        at += trial.size


main()
