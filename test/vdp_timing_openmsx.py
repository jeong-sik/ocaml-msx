"""Finds when the VDP changes its status on openMSX, for vdp_timing_openmsx_test.

    python3 test/vdp_timing_openmsx.py OPENMSX > test/vdp_timing_openmsx.txt

A Z80 program runs a list of trials. Each sets the registers, locks onto the VDP
to the cycle and then reads a status register at a given line and cycle. The
program and what it read go to the text file; the test runs the same bytes on
this emulator. OPENMSX is the binary of openMSX 22.0 or later.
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


def lock():
    """A routine that ends LOCKED cycles before display line 0."""

    def test(mask, leave_if_set, turn):  # IN A,(99h) 12; AND mask 8; JR 8 or 13; JP 11
        body = spend(turn - 12 - 8 - 8 - 11)
        nonlocal code
        start = ORIGIN + 16 + len(code)
        code += bytes([0xDB, 0x99, 0xE6, mask, 0x20 if leave_if_set else 0x28, len(body) + 3])
        code += body + b"\xc3" + word(start)

    hr, vr = 0x20, 0x40
    code = reg(15, 2)
    code += bytes([0xDB, 0x99, 0xE6, hr, 0x28, 0xFA])  # until HR is 1
    code += bytes([0xDB, 0x99, 0xE6, hr, 0x20, 0xFA])  # until HR is 0
    # Each read is a cycle later in the line than the last, so the first to see
    # HR is at the cycle in which it rises.
    test(hr, True, LINE + 1)
    # From here on at a fixed place in the line: until VR rises, and falls.
    test(vr, True, LINE)
    test(vr, False, LINE)
    return code + b"\xc9"


HR_RISES = {False: 214, True: 209}  # in text modes or not
IN_TO_PORT = 9  # from the start of IN A,(n) to its access


def locked(text):
    leave = 12 + 8 + 13  # from a read to the next after it
    read = (HR_RISES[text] + 2 * leave) % LINE  # in the line in which VR falls
    return LINE - (read - IN_TO_PORT + leave + 11)  # RET 11


def trial(registers, status, reads):
    """The status register at each (line, cycle) of [reads], in order."""
    text = (0, 0x00) in registers
    code = b"\xcd" + word(ORIGIN + 16 + len(lock()))  # CALL screen_5
    code += b"".join(reg(r, v) for r, v in registers)
    code += (b"\xcd" + word(ORIGIN + 16)) * 2  # CALL lock, once more in a whole frame
    now = -locked(text)
    for s in (0, 1):  # reading them clears their flags
        step = reg(15, s) + b"\xdb\x99"
        code, now = code + step, now + 40 + 12
    code, now = code + reg(15, status), now + 40
    for line, cycle in reads:
        at = line * LINE + cycle - IN_TO_PORT
        code += spend(at - now) + b"\xdb\x99\x77\x23"  # IN 12; LD (HL),A 8; INC HL 7
        now = at + 12 + 8 + 7
    return code


trials = []


def around(name, registers, status, bit, line, cycle):
    """One read in each frame, at the cycles before and after the bit changes."""
    for at in range(cycle - 5, cycle + 5):
        reads = [(line, at)]
        trials.append((f"{name}, line {line} cycle {at}", trial(registers, status, reads), 1, bit))


def along(name, registers, status, bit, cycle):
    """A read in each line, a cycle later than in the one before."""
    reads = [(100 + n, cycle - 5 + n) for n in range(10)]
    title = f"{name}, from line 100 cycle {cycle - 5}"
    trials.append((title, trial(registers, status, reads), len(reads), bit))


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


def program():
    routines = lock() + b"".join(reg(r, v) for r, v in SCREEN_5) + b"\xc9"
    code = b"AB" + word(ORIGIN + 16 + len(routines)) + bytes(12) + routines
    code += b"\xf3\x31\x00\xf0\x21" + word(RESULTS)  # DI; LD SP,F000h; LD HL,results
    code += b"".join(body for _, body, _, _ in trials)
    end = ORIGIN + len(code) + 5
    code += b"\x3e\x5a\x32" + word(DONE) + b"\xc3" + word(end)  # LD (done),5Ah; JP to itself
    assert len(code) <= 0x4000 and end == ORIGIN + len(code) - 3
    return code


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
    code, size = program(), sum(count for _, _, count, _ in trials)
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
    for name, _, count, bit in trials:
        print(raw[at : at + count].hex(), f"{bit:02x}", name)
        at += count


main()
