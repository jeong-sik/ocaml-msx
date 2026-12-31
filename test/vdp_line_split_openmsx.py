"""Finds the line a register write changes on openMSX, for vdp_line_split_openmsx_test.

    python3 test/vdp_line_split_openmsx.py OPENMSX > test/vdp_line_split_openmsx.txt

A Z80 program halts until the interrupt of line 98, waits for a number of NOPs
and writes a register. The text file has the program and, for each register and
number of NOPs, how many of five frames in a row change from line 100 on and
how many from line 101 on. HALT ends on one of five cycles, another one each
frame, so the five frames tell the cycle. The test runs the same bytes here.
OPENMSX is the binary of openMSX 22.0 or later. It opens a window for a few
seconds.
"""

import pathlib
import struct
import subprocess
import sys
import tempfile
import zlib

LINE = 98
FRAMES = 5
NOPS = range(29, 41)
SLIDE = 48
PARAMETERS = 0xC010  # where the NOPs start, the value, the register, the old value

# name, register, value, value before, dot that shows the change
WRITES = [
    ("R#7", 7, 0x05, 0x0A, 0),
    ("R#1 BL", 1, 0x00, 0x40, 4),
    ("R#18", 18, 0x08, 0x00, 4),
]


def pairs(*registers):
    return bytes(x for r, v in registers for x in (v, 0x80 | r))


def fill(width, colour):
    corner = [(36, 0), (37, 0), (38, 0), (39, 0), (40, width), (41, 0), (42, 192), (43, 0)]
    return corner + [(44, colour), (45, 0), (46, 0xC0)]


def word(n):
    return bytes([n & 0xFF, n >> 8])


# SCREEN 5 without sprites: colour 9, and colour 0, which shows R#7, in the
# first two dots.
SCREEN = pairs(
    (0, 0x06), (1, 0x40), (2, 0x1F), (7, 0x0A), (8, 0x0A), (9, 0), (18, 0), (19, LINE), (23, 0),
    *fill(0, 0x99), (15, 2),
)
COLUMN = pairs(*fill(2, 0x00))
INTERRUPT = pairs((15, 0), (0, 0x16))

HANDLER = (
    b"\x2a" + word(PARAMETERS) + b"\xe9"  # LD HL,(start); JP (HL)
    + bytes(SLIDE)
    + b"\x23"  # INC HL: 7 cycles, which puts the line's start inside the five
    + b"\x3a" + word(PARAMETERS + 2) + b"\xd3\x99"  # the write
    + b"\x3a" + word(PARAMETERS + 3) + b"\xd3\x99"
    + b"\x3e\x01\xd3\x99\x3e\x8f\xd3\x99\xdb\x99"  # S#1: the interrupt is over
    + b"\x3e\x00\xd3\x99\x3e\x8f\xd3\x99\xdb\x99"
    + b"\x01\x20\x03\x0b\x78\xb1\x20\xfb"  # to the lower border
    + b"\x3a" + word(PARAMETERS + 4) + b"\xd3\x99"  # the old value
    + b"\x3a" + word(PARAMETERS + 3) + b"\xd3\x99"
    + b"\x23"  # INC HL: 7 cycles, so that HALT ends on another cycle next time
    + b"\xfb\xed\x4d"
)


def send(table, at):
    return b"\x21" + word(at) + bytes([0x06, len(table), 0x0E, 0x99, 0xED, 0xB3])


READY = b"\xdb\x99\xe6\x01\x20\xfa"  # until S#2 CE is 0


def program():
    """At 0x4010. The interrupt goes through a table at 0xC100 to 0xC2C2."""

    def main(screen, column, interrupt, nothing, handler):
        return (
            b"\xf3\x31\x00\xf0"
            + b"\x21\x00\xc1\x11\x01\xc1\x01\x00\x01\x36\xc2\xed\xb0"
            + b"\x3e\xc1\xed\x47\xed\x5e"
            + b"\x3e\xc3\x32\xc2\xc2\x21" + word(handler) + b"\x22\xc3\xc2"
            + send(SCREEN, screen) + READY + send(COLUMN, column) + READY
            + b"\x21" + word(nothing) + b"\x11" + word(PARAMETERS) + b"\x01\x05\x00\xed\xb0"
            + send(INTERRUPT, interrupt)
            + b"\xfb\x76\x18\xfd"
        )

    screen = 0x4010 + len(main(0, 0, 0, 0, 0))
    column = screen + len(SCREEN)
    interrupt = column + len(COLUMN)
    nothing = interrupt + len(INTERRUPT)
    handler = nothing + 5
    slide_end = handler + 4 + SLIDE
    # Until the first trial the handler writes what R#7 has.
    write_nothing = bytes([*word(slide_end), 0x0A, 0x87, 0x0A])
    head = b"AB\x10\x40".ljust(16, b"\0")
    code = main(screen, column, interrupt, nothing, handler)
    return head + code + SCREEN + COLUMN + INTERRUPT + write_nothing + HANDLER, slide_end


TCL = """
after realtime 240 exit
set save_settings_on_exit false
foreach {setting value} {
  renderer SDLGL-PP fullscreen off scale_factor 1 gamma 1.0 brightness 0
  contrast 0 noise 0 mute on maxframeskip 0 throttle off
} { set $setting $value }
# A light gun makes openMSX draw the frames it would skip on a busy machine.
plug joyporta gunstick
proc trial {n} {
  if {$n == [llength $::trials]} { exit }
  set at $::parameters
  foreach byte [lindex $::trials $n] { debug write memory $at $byte; incr at }
  after frame [list skip $n]
}
proc skip {n} { after frame [list shoot $n 0] }
proc shoot {n shot} {
  screenshot -raw -doublesize $::dir/$n.$shot.png
  incr shot
  after frame [expr {$shot < $::shots ? [list shoot $n $shot] : [list trial [expr {$n + 1}]]}]
}
after time 6 { set throttle on; trial 0 }
"""


def columns(path, count):
    """The first pixels of each row of a 640 x 480 picture."""
    raw = path.read_bytes()
    at, data = 8, b""
    while at < len(raw):
        size, kind = struct.unpack(">I4s", raw[at : at + 8])
        if kind == b"IHDR":
            assert struct.unpack(">IIBB", raw[at + 8 : at + 18]) == (640, 480, 8, 2)
        if kind == b"IDAT":
            data += raw[at + 8 : at + 8 + size]
        at += 12 + size
    data, stride, wide = zlib.decompress(data), 1 + 640 * 3, count * 3
    rows, above = [], bytes(wide)
    for y in range(480):
        kind, row = data[y * stride], bytearray(data[y * stride + 1 : y * stride + 1 + wide])
        for i in range(wide):
            left, corner = (row[i - 3], above[i - 3]) if i >= 3 else (0, 0)
            up = above[i]
            near = left + up - corner
            paeth = min((left, up, corner), key=lambda v: abs(near - v))
            row[i] = (row[i] + (0, left, up, (left + up) // 2, paeth)[kind]) & 0xFF
        above = bytes(row)
        rows.append(above)
    return rows


def first_changed(path, dot):
    x = (64 + 2 * dot) * 3
    colours = [row[x : x + 3] for row in columns(path, 80)[48:432:2]]
    return next((y for y, colour in enumerate(colours) if colour != colours[0]), None)


def main():
    code, slide_end = program()
    trials = [(write, nops) for write in WRITES for nops in NOPS]
    with tempfile.TemporaryDirectory() as name:
        folder = pathlib.Path(name)
        (folder / "cart.rom").write_bytes(code.ljust(0x4000, b"\0"))
        bytes_of = [
            [*word(slide_end - nops), value, 0x80 | register, before]
            for (_, register, value, before, _), nops in trials
        ]
        lists = " ".join("{" + " ".join(map(str, t)) + "}" for t in bytes_of)
        head = f"set dir {{{folder}}}\nset shots {FRAMES}\nset parameters {PARAMETERS}\nset trials {{{lists}}}\n"
        (folder / "go.tcl").write_text(head + TCL)
        subprocess.run(
            [sys.argv[1], "-machine", "C-BIOS_MSX2", "-carta", folder / "cart.rom", "-script", folder / "go.tcl"],
            check=True, capture_output=True, timeout=300,
            env={"HOME": str(folder), "PATH": "/usr/bin:/bin", "SDL_MAC_BACKGROUND_APP": "1"},
        )
        version = subprocess.run([sys.argv[1], "--version"], capture_output=True, text=True).stdout
        print("#", version.splitlines()[0], "C-BIOS_MSX2, by vdp_line_split_openmsx.py")
        print("program", code.hex())
        for n, ((title, _, _, _, dot), nops) in enumerate(trials):
            lines = [first_changed(folder / f"{n}.{shot}.png", dot) for shot in range(FRAMES)]
            assert set(lines) <= {LINE + 2, LINE + 3}, (title, nops, lines)
            print("trial", *bytes_of[n], dot, lines.count(LINE + 2), lines.count(LINE + 3), f"{title}, {nops} NOPs")


main()
