"""Measures VDP commands on openMSX for vdp_engine_openmsx_test.

    python3 test/vdp_engine_openmsx.py OPENMSX > test/vdp_engine_openmsx.txt

A Z80 program runs a list of trials. Each locks onto the VDP to the cycle,
sends R#32-R#46 with OTIR, waits a few NOPs and counts how often S#2 still
shows CE. The counts and the program itself go to the text file; the test runs
the same bytes on this emulator. OPENMSX is the binary of openMSX 22.0 or
later: the command timing before it was another one.
"""

import pathlib
import subprocess
import sys
import tempfile

ORIGIN = 0x4000
RESULTS = 0xC800
TRIAL_PTR = 0xC000
DONE = 0xC002

code = bytearray(b"AB\x10\x40").ljust(0x10, b"\0")
labels = {}
fixes = []


def here():
    return ORIGIN + len(code)


def label(name):
    labels[name] = here()


def b(*xs):
    code.extend(xs)


def word(target):
    if isinstance(target, str):
        fixes.append((len(code), target, False))
        b(0, 0)
    else:
        b(target & 0xFF, target >> 8)


def jump(op, target, relative=False):
    b(op)
    if relative:
        fixes.append((len(code), target, True))
        b(0)
    else:
        word(target)


JP, JP_NZ, JP_Z, JR_C, JR_Z, JR_NZ = 0xC3, 0xC2, 0xCA, 0x38, 0x28, 0x20
HR, VR = 0x20, 0x40


def ld_a(v):
    b(0x3E, v)


def out(port):
    b(0xD3, port)


def reg(r, v):
    ld_a(v)
    out(0x99)
    ld_a(0x80 | r)
    out(0x99)


def status_bit(mask):
    b(0xDB, 0x99, 0xE6, mask)  # IN A,(99h) 12; AND mask 8


def spend(djnz, fill):
    b(0x06, djnz, 0x10, 0xFE)  # LD B,n 8; DJNZ 14n - 5
    for cycles in fill:
        b(*{5: [0x00], 8: [0x3E, 0x00]}[cycles])  # NOP; LD A,0


def command(sx=0, sy=0, dx=0, dy=0, nx=0, ny=0, col=0, arg=0, cmr=0):
    return bytes([sx & 255, sx >> 8, sy & 255, sy >> 8, dx & 255, dx >> 8, dy & 255, dy >> 8,
                  nx & 255, nx >> 8, ny & 255, ny >> 8, col, arg, cmr])


COMMANDS = [
    ("HMMV", command(dx=0, dy=300, nx=128, ny=4, col=0x11, cmr=0xC0)),
    ("HMMM", command(sx=0, sy=300, dx=0, dy=310, nx=128, ny=4, cmr=0xD0)),
    ("YMMM", command(sy=300, dx=128, dy=320, ny=4, cmr=0xE0)),
    ("LMMV", command(dx=0, dy=330, nx=32, ny=3, col=5, cmr=0x80)),
    ("LMMM", command(sx=0, sy=300, dx=1, dy=340, nx=32, ny=3, cmr=0x90)),
    ("LINE-x", command(dx=10, dy=350, nx=100, ny=30, col=7, cmr=0x70)),
    ("LINE-y", command(dx=10, dy=350, nx=60, ny=20, col=7, arg=1, cmr=0x70)),
    ("SRCH", command(sx=100, sy=500, col=0x0F, cmr=0x60)),
    ("PSET", command(dx=5, dy=360, col=3, cmr=0x50)),
    ("POINT", command(sx=5, sy=360, cmr=0x40)),
    ("HMMV-1", command(dx=0, dy=370, nx=2, ny=1, col=0x22, cmr=0xC0)),
]
SCREENS = [("off", 0x00, 0x08), ("sprites-off", 0x40, 0x0A), ("sprites-on", 0x40, 0x08)]
# How the trials wait: the loop, the display line they start near, the NOPs.
WAITS = (
    [("poll", 20, nops) for nops in range(8)]
    + [("write", 20, nops) for nops in (0, 3, 6)]
    + [("poll", 188, nops) for nops in (0, 5)]
)
NOPS = 7

b(0xF3, 0x31, 0x00, 0xF0)  # DI; LD SP,F000h
# SCREEN 5, 192 lines, 60 Hz, the sprite table with its end marker at 7600h
for r, v in [(0, 0x06), (1, 0x00), (2, 0x1F), (5, 0xEF), (6, 0x0F), (7, 0), (8, 0x08),
             (9, 0), (11, 0), (14, 1), (18, 0), (23, 0)]:
    reg(r, v)
ld_a(0x00), out(0x99), ld_a(0x76), out(0x99), ld_a(0xD8), out(0x98)
b(0xFD, 0x21), word(RESULTS)  # LD IY,results
b(0x21), word("trials")  # LD HL,trials
b(0x22), word(TRIAL_PTR)  # LD (ptr),HL
reg(17, 32)
b(0x21), word("clear")
b(0x01, 0x9B, 15, 0xED, 0xB3)  # LD BC,0F9Bh; OTIR
reg(15, 2)
label("clearing")
b(0xDB, 0x99, 0x0F)
jump(JR_C, "clearing", relative=True)

label("trial")
b(0x2A), word(TRIAL_PTR)  # LD HL,(ptr)
b(0x7E, 0xFE, 0xFF)  # LD A,(HL); CP FFh
jump(JP_Z, "finish")
for r in (1, 8):
    out(0x99), ld_a(0x80 | r), out(0x99)
    b(0x23, 0x7E)  # INC HL; LD A,(HL)
b(0xD9, 0x4F, 0xD9)  # C' = the lines to wait
b(0x23, 0x5E, 0x23, 0x56, 0x23, 0xD5, 0xDD, 0xE1)  # IX = where to wait for CE
b(0x5E, 0x23, 0x56, 0x23)  # DE = the command
b(0x22), word(TRIAL_PTR)
b(0xEB)  # EX DE,HL
reg(14, 7)  # the CPU writes to 1C000h on
ld_a(0x00), out(0x99), ld_a(0x40), out(0x99)
reg(17, 32)
reg(15, 2)
b(0x01, 0x9B, 15, 0x11, 0x00, 0x00, 0xD9)  # LD BC,0F9Bh; LD DE,0; EXX
# Start from the fall of HR: from there its rise is most of a line away.
label("hr_high")
status_bit(HR)
jump(JR_Z, "hr_high", relative=True)
label("hr_low")
status_bit(HR)
jump(JR_NZ, "hr_low", relative=True)
# 229 cycles a turn: each read is a cycle later in the line than the last, so
# the first to see HR is at the cycle in which it rises.
label("hr_edge")
status_bit(HR)
jump(JR_NZ, "locked", relative=True)
spend(13, [5])
jump(JP, "hr_edge")
label("locked")
# 228 cycles a turn, at a fixed place in the line: wait for VR and its fall.
label("vr_high")
status_bit(VR)
jump(JR_NZ, "vr_low", relative=True)
spend(12, [8, 5, 5])
jump(JP, "vr_high")
label("vr_low")
status_bit(VR)
jump(JR_Z, "lines", relative=True)
spend(12, [8, 5, 5])
jump(JP, "vr_low")
label("lines")
spend(14, [8, 5])
b(0x0D)  # DEC C
jump(JP_NZ, "lines")
b(0xD9, 0xED, 0xB3, 0xDD, 0xE9)  # EXX; OTIR; JP (IX)
for loop, body in [("poll", [0x13, 0x0F]), ("write", [0x13, 0x0F, 0xD3, 0x98])]:
    for left in range(NOPS, -1, -1):
        label(f"{loop}{left}")
        if left:
            b(0x00)
    b(0xDB, 0x99, *body)  # IN A,(99h); INC DE; RRCA; OUT (98h),A
    jump(JR_C, f"{loop}0", relative=True)
    jump(JP, "store")
label("store")
b(0xFD, 0x73, 0, 0xFD, 0x72, 1, 0xFD, 0x23, 0xFD, 0x23)  # (IY) = DE; IY += 2
jump(JP, "trial")
label("finish")
ld_a(0x5A)
b(0x32), word(DONE)
label("stop")
jump(JP, "stop")

label("clear")
b(*command(dx=0, dy=256, nx=0, ny=256, cmr=0xC0))
for name, params in COMMANDS:
    label(name)
    b(*params)
label("trials")
trials = []
for loop, line, nops in WAITS:
    for screen, r1, r8 in SCREENS:
        # openMSX 22.0 loses engine time here. When the VDP spends a slot on
        # a read of no use, which it does with sprites off only, openMSX moves
        # its engine past that slot without first making the accesses due
        # before it (VDP::execCpuVramDummy). vdp_engine_test covers these.
        if loop == "write" and screen == "sprites-off":
            continue
        for name, _ in COMMANDS:
            trials.append(f"{name} {screen} {loop} line {line} nops {nops}")
            b(r1, r8, line)
            word(f"{loop}{nops}")
            word(name)
b(0xFF)
for at, target, relative in fixes:
    if relative:
        offset = labels[target] - (ORIGIN + at + 1)
        assert -128 <= offset <= 127, target
        code[at] = offset & 0xFF
    else:
        code[at] = labels[target] & 0xFF
        code[at + 1] = labels[target] >> 8
assert len(code) <= 0x4000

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

with tempfile.TemporaryDirectory() as folder:
    folder = pathlib.Path(folder)
    cart, script, result = folder / "cart.rom", folder / "look.tcl", folder / "result"
    cart.write_bytes(bytes(code).ljust(0x4000, b"\0"))
    script.write_text(TCL % (DONE, result, RESULTS, 2 * len(trials)))
    subprocess.run(
        [sys.argv[1], "-machine", "C-BIOS_MSX2", "-carta", cart, "-script", script],
        check=True, stdout=sys.stderr, env={"HOME": str(folder), "PATH": "/usr/bin:/bin"},
    )
    raw = result.read_bytes()

version = subprocess.run([sys.argv[1], "--version"], capture_output=True, text=True).stdout
print("#", version.splitlines()[0], "C-BIOS_MSX2, by vdp_engine_openmsx.py")
print("program", bytes(code).hex())
for k, name in enumerate(trials):
    print(raw[2 * k] | raw[2 * k + 1] << 8, name)
