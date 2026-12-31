"""Takes pictures of VDP set-ups on openMSX for vdp_screens_openmsx_test.

    python3 test/vdp_screens_openmsx.py OPENMSX > test/vdp_screens_openmsx.txt

Each scene sets the registers, fills VRAM with a fixed sequence and keeps what
openMSX shows of the 256 dots (512 half dots) by 192 or 212 lines of the
display. The text file has the set-ups and a digest of every 8 lines; the test
makes the same set-ups here. OPENMSX is the binary of openMSX 22.0 or later. It
opens a window for a few seconds.
"""

import hashlib
import pathlib
import struct
import subprocess
import sys
import tempfile
import zlib

BAND = 8
SPRITES_OFF = 0x0A  # R#8: VR as the BIOS sets it, and SPD
TP = 0x20  # R#8: colour 0 is a colour
LN = 0x80  # R#9: 212 lines
EO = 0x04  # R#9: the page changes with the field

ALL = (0x0000, 0x20000, 29)
G4_PAGES = [(0x8000 * page, 0x8000, 3 + 2 * page) for page in range(4)]
PLANAR_PAGES = [(0x10000 * page, 0x10000, 3 + 2 * page) for page in range(2)]

TEXT1 = {0: 0x00, 1: 0x50, 2: 0x00, 4: 0x01, 7: 0xF4}
TEXT2 = {0: 0x04, 1: 0x50, 2: 0x03, 3: 0x27, 4: 0x02, 7: 0xF4}
TEXT2_VRAM = [(0x0000, 0x800, 3), (0x0800, 0x200, 11), (0x1000, 0x800, 7)]
G1 = {0: 0x00, 1: 0x40, 2: 0x06, 3: 0x80, 4: 0x00, 7: 0x04}
G2 = {0: 0x02, 1: 0x40, 2: 0x06, 3: 0xFF, 4: 0x03, 7: 0x04}
G3 = {**G2, 0: 0x04}
MULTICOLOR = {0: 0x00, 1: 0x48, 2: 0x06, 4: 0x00, 7: 0x04}
G4 = {0: 0x06, 1: 0x40, 2: 0x1F, 7: 0x04}
G5 = {**G4, 0: 0x08}
G6 = {**G4, 0: 0x0A}
G7 = {**G4, 0: 0x0E}

# name, registers, fills, frames in a row
SCENES = [
    ("TEXT1", TEXT1, [ALL], 1),
    ("TEXT1 scrolled", {**TEXT1, 23: 37}, [ALL], 1),
    ("TEXT1 212 lines", {**TEXT1, 9: LN}, [ALL], 1),
    ("TEXT1 R#2 = 5, 212 lines", {**TEXT1, 2: 0x05, 9: LN}, [ALL], 1),
    ("TEXT1 colour 0, TP", {**TEXT1, 7: 0x05, 8: SPRITES_OFF | TP}, [ALL], 1),
    ("TEXT2", TEXT2, TEXT2_VRAM, 1),
    ("TEXT2 212 lines", {**TEXT2, 9: LN, 23: 5}, [ALL], 1),
    ("TEXT2 R#2 = 1", {**TEXT2, 2: 0x01}, [ALL], 1),
    ("TEXT2 R#2 = 6", {**TEXT2, 2: 0x06}, [ALL], 1),
    ("TEXT2 marked, ON", {**TEXT2, 12: 0x2A, 13: 0xF0}, TEXT2_VRAM, 1),
    ("TEXT2 marked, ON, 212 lines", {**TEXT2, 9: LN, 12: 0x2A, 13: 0xF0}, [ALL], 1),
    ("TEXT2 marked, ON, fore 0", {**TEXT2, 12: 0x0A, 13: 0xF0}, TEXT2_VRAM, 1),
    ("TEXT2 marked, ON, back 0", {**TEXT2, 12: 0xA0, 13: 0xF0}, TEXT2_VRAM, 1),
    ("TEXT2 marked, ON, R#3 = 20", {**TEXT2, 3: 0x20, 12: 0x2A, 13: 0xF0}, [ALL], 1),
    ("TEXT2 marked, OFF", {**TEXT2, 12: 0x2A, 13: 0x0F}, TEXT2_VRAM, 1),
    ("TEXT2 colour 0", {**TEXT2, 7: 0x04, 12: 0x2A}, TEXT2_VRAM, 1),
    ("GRAPHIC1 212 lines", {**G1, 9: LN}, [ALL], 1),
    ("GRAPHIC1 212 lines, scrolled", {**G1, 9: LN, 23: 37}, [ALL], 1),
    ("GRAPHIC2 212 lines", {**G2, 9: LN}, [ALL], 1),
    ("GRAPHIC2 212 lines, scrolled", {**G2, 9: LN, 23: 200}, [ALL], 1),
    ("GRAPHIC2 masked tables", {**G2, 3: 0x9F, 4: 0x02}, [ALL], 1),
    ("GRAPHIC3 212 lines, scrolled", {**G3, 9: LN, 23: 200}, [ALL], 1),
    ("MULTICOLOR 212 lines", {**MULTICOLOR, 9: LN}, [ALL], 1),
    ("MULTICOLOR scrolled, TP", {**MULTICOLOR, 8: SPRITES_OFF | TP, 23: 37}, [ALL], 1),
    ("GRAPHIC4 page 0", G4, G4_PAGES, 1),
    ("GRAPHIC4 page 1", {**G4, 2: 0x3F}, G4_PAGES, 1),
    ("GRAPHIC4 page 2, 212 lines", {**G4, 2: 0x5F, 9: LN, 23: 100}, G4_PAGES, 1),
    ("GRAPHIC4 R#2 = 1E", {**G4, 2: 0x1E}, G4_PAGES, 1),
    ("GRAPHIC4 R#2 = 60", {**G4, 2: 0x60, 23: 9}, G4_PAGES, 1),
    ("GRAPHIC4 page 1, blink ON", {**G4, 2: 0x3F, 13: 0xF0}, G4_PAGES, 1),
    ("GRAPHIC4 page 3, blink ON", {**G4, 2: 0x7F, 13: 0xF0}, G4_PAGES, 1),
    ("GRAPHIC4 page 3, EO", {**G4, 2: 0x7F, 9: EO}, G4_PAGES, 4),
    ("GRAPHIC4 page 1, EO, blink ON", {**G4, 2: 0x3F, 9: EO, 13: 0xF0}, G4_PAGES, 2),
    ("GRAPHIC5 R#2 = 2F", {**G5, 2: 0x2F}, G4_PAGES, 1),
    ("GRAPHIC6 page 1", {**G6, 2: 0x3F}, PLANAR_PAGES, 1),
    ("GRAPHIC6 R#2 = 5D", {**G6, 2: 0x5D}, PLANAR_PAGES, 1),
    ("GRAPHIC7 page 1, EO", {**G7, 2: 0x3F, 9: EO}, PLANAR_PAGES, 4),
    ("GRAPHIC7 page 1, blink ON", {**G7, 2: 0x3F, 13: 0xF0}, PLANAR_PAGES, 1),
    ("TEXT1 moved 1 right, 1 down", {**TEXT1, 18: 0xFF}, [ALL], 1),
    ("TEXT2 moved 7 left, 3 up", {**TEXT2, 18: 0x37}, TEXT2_VRAM, 1),
    ("GRAPHIC2 moved 8 right, 8 down, 212 lines", {**G2, 9: LN, 18: 0x88}, [ALL], 1),
    ("MULTICOLOR moved 7 up", {**MULTICOLOR, 18: 0x70}, [ALL], 1),
    ("GRAPHIC4 moved 1 left", {**G4, 18: 0x01}, G4_PAGES, 1),
    ("GRAPHIC4 moved 7 left, 7 up, 212 lines", {**G4, 9: LN, 18: 0x77}, G4_PAGES, 1),
    ("GRAPHIC5 moved 3 right, 2 down", {**G5, 7: 0x06, 18: 0xED}, G4_PAGES, 1),
    ("GRAPHIC6 moved 8 right", {**G6, 18: 0x08}, PLANAR_PAGES, 1),
    ("GRAPHIC7 moved 4 right, 4 up", {**G7, 7: 0x5A, 18: 0x4C}, PLANAR_PAGES, 1),
    ("GRAPHIC4 blanked", {**G4, 1: 0x00}, G4_PAGES, 1),
    ("GRAPHIC5 blanked", {**G5, 1: 0x00, 7: 0x06}, G4_PAGES, 1),
    ("GRAPHIC7 blanked", {**G7, 1: 0x00, 7: 0x5A}, PLANAR_PAGES, 1),
]

DEFAULTS = {3: 0, 4: 0, 7: 0, 8: SPRITES_OFF, 9: 0, 10: 0, 12: 0, 13: 0, 18: 0, 23: 0}


def fill(vram, start, count, seed):
    """No two lines of the display get the same bytes."""
    state = seed
    for at in range(start, start + count):
        state = (state * 1103515245 + 12345) & 0x7FFFFFFF
        vram[at] = state >> 16 & 0xFF


def png_rows(path):
    raw = path.read_bytes()
    at, data, width, height = 8, b"", 0, 0
    while at < len(raw):
        size, kind = struct.unpack(">I4s", raw[at : at + 8])
        body = raw[at + 8 : at + 8 + size]
        at += 12 + size
        if kind == b"IHDR":
            width, height, depth, colour = struct.unpack(">IIBB", body[:10])
            assert (depth, colour) == (8, 2), "an RGB picture"
        elif kind == b"IDAT":
            data += body
    assert (width, height) == (640, 480)
    data, stride = zlib.decompress(data), width * 3
    rows, above = [], bytes(stride)
    for y in range(height):
        kind = data[y * (stride + 1)]
        row = bytearray(data[y * (stride + 1) + 1 : (y + 1) * (stride + 1)])
        for i in range(stride):
            left = row[i - 3] if i >= 3 else 0
            up, corner = above[i], above[i - 3] if i >= 3 else 0
            if kind == 1:
                guess = left
            elif kind == 2:
                guess = up
            elif kind == 3:
                guess = (left + up) // 2
            elif kind == 4:
                near = left + up - corner
                guess = min((left, up, corner), key=lambda v: abs(near - v))
            else:
                guess = 0
            row[i] = (row[i] + guess) & 0xFF
        above = bytes(row)
        rows.append(above)
    return rows


def display(rows, wide, lines):
    """The display area of a 640 x 480 picture, at the width of the mode."""
    shown = []
    for y in range(lines):
        row = rows[(240 - lines) // 2 * 2 + 2 * y][64 * 3 : 576 * 3]
        dots = [row[i : i + 3] for i in range(0, len(row), 3)]
        if not wide:
            assert dots[::2] == dots[1::2], "one dot is two half dots"
            dots = dots[::2]
        shown.append(b"".join(dots))
    return shown


TCL = """
after realtime 240 exit
set save_settings_on_exit false
foreach {setting value} {
  renderer SDLGL-PP fullscreen off scale_factor 1 gamma 1.0 brightness 0
  contrast 0 noise 0 mute on maxframeskip 0 throttle off
} { set $setting $value }
# A light gun makes openMSX draw the frames it would skip on a busy machine.
plug joyporta gunstick
proc shoot {scene shots shot} {
  screenshot -raw -doublesize $::dir/$scene.$shot.png
  set f [open $::dir/$scene.$shot.s2 w]
  puts $f [debug read {VDP status regs} 2]
  close $f
  incr shot
  if {$shot < $shots} {
    after frame [list shoot $scene $shots $shot]
  } else {
    scene [expr {$scene + 1}]
  }
}
proc show {scene r1 shots} {
  set f [open $::dir/$scene.vram rb]
  debug write_block VRAM 0 [read $f]
  close $f
  debug write {VDP regs} 1 $r1
  after time 0.06 [list after frame [list shoot $scene $shots 0]]
}
proc scene {n} {
  if {$n == $::scenes} { exit } else { source $::dir/$n.tcl }
}
after time 5 { set throttle on; scene 0 }
"""


def take_pictures(openmsx, folder):
    # DI; JR $: nothing else touches the VDP.
    (folder / "cart.rom").write_bytes(b"AB\x10\x40".ljust(16, b"\0") + b"\xf3\x18\xfe".ljust(0x3FF0, b"\0"))
    for n, (_, registers, fills, shots) in enumerate(SCENES):
        vram = bytearray(0x20000)
        for start, count, seed in fills:
            fill(vram, start, count, seed)
        (folder / f"{n}.vram").write_bytes(vram)
        registers = {**DEFAULTS, **registers}
        script = ["debug write {VDP regs} 1 0"]
        script += [f"debug write {{VDP regs}} {r} {v}" for r, v in registers.items() if r != 1]
        # The mode, and with it the order of the bytes in VRAM, changes a line
        # after the registers do.
        script.append(f"after time 0.001 {{ show {n} {registers[1]} {shots} }}")
        (folder / f"{n}.tcl").write_text("\n".join(script))
    head = f"set dir {{{folder}}}\nset scenes {len(SCENES)}\n"
    (folder / "go.tcl").write_text(head + TCL)
    subprocess.run(
        [openmsx, "-machine", "C-BIOS_MSX2", "-carta", folder / "cart.rom", "-script", folder / "go.tcl"],
        check=True, capture_output=True, timeout=300,
        env={"HOME": str(folder), "PATH": "/usr/bin:/bin", "SDL_MAC_BACKGROUND_APP": "1"},
    )


def main():
    with tempfile.TemporaryDirectory() as name:
        folder = pathlib.Path(name)
        take_pictures(sys.argv[1], folder)
        version = subprocess.run([sys.argv[1], "--version"], capture_output=True, text=True).stdout
        print("#", version.splitlines()[0], "C-BIOS_MSX2, by vdp_screens_openmsx.py")
        for n, (title, registers, fills, shots) in enumerate(SCENES):
            registers = {**DEFAULTS, **registers}
            wide = registers[0] & 0x0E in (0x08, 0x0A) or registers[0] & 0x04 and registers[1] & 0x10
            lines = 212 if registers[9] & LN else 192
            print("scene", title)
            print("regs", *(f"{r}={v:02x}" for r, v in sorted(registers.items())))
            print("fill", *(f"{start:x},{count:x},{seed:x}" for start, count, seed in fills))
            print("size", 512 if wide else 256, lines)
            for shot in range(shots):
                rows = display(png_rows(folder / f"{n}.{shot}.png"), wide, lines)
                bands = [b"".join(rows[y : y + BAND]) for y in range(0, lines, BAND)]
                field = int((folder / f"{n}.{shot}.s2").read_text()) >> 1 & 1
                print("frame", field, *(hashlib.md5(band).hexdigest()[:8] for band in bands))


main()
