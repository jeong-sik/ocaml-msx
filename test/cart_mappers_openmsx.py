"""Records what cartridges show on openMSX, for cart_mappers_openmsx_test.

    python3 test/cart_mappers_openmsx.py OPENMSX > test/cart_mappers_openmsx.txt

Each cartridge is a ROM whose 8KB banks carry their number. A Z80 program writes
to the cartridge slot and after each write reads two bytes of each of its eight
8KB pages. A cartridge's line has its type, its number of 8KB banks and, in hex,
the bytes it has after them, if any. The writes and what the program read go to
the text file; the test makes the same writes on this emulator. OPENMSX is the
binary of openMSX 22.0 or later.
"""

import pathlib
import random
import subprocess
import sys
import tempfile

BANK = 0x2000
# Where a bank carries its number, and its number with bit 7 turned over
MARKS = (0x100, 0x900)
WRITES = 32

# The type as openMSX's software database names it, and how many 8KB banks
CARTS = [
    ("Konami", (16, 24)),
    ("ASCII8", (16, 24)),
    ("ASCII16", (16, 24)),
    ("8kB", (16, 24)),
    ("16kB", (16, 24)),
    ("R-Type", (48, 128)),
    ("HarryFox", (8, 16)),
    ("CrossBlaim", (8, 16)),
    ("WonderKid", (8, 16)),
    ("SuperLodeRunner", (16, 24)),
    ("Majutsushi", (16, 24)),
]
WITH_SRAM = [
    ("ASCII8SRAM2", (16, 24)),
    ("ASCII8SRAM8", (16, 24)),
    ("KoeiSRAM32", (32, 24)),
    ("Wizardry", (16, 24)),
    ("ASCII16SRAM2", (16, 40)),
    ("ASCII16SRAM8", (16, 40)),
]
# ROMs without bank registers. openMSX 22.0 maps Page01 to page 0 alone
# (RomPageNN.cc has 0x0011 for 0b0011), so it is not here; its database has none.
PLAIN = [
    *(kind + start for kind in ("Mirrored", "Normal") for start in ("", "0000", "4000", "8000", "C000")),
    *("Page0", "Page1", "Page2", "Page12", "Page012", "Page3", "Page23", "Page123", "Page0123"),
]
PLAIN_BANKS = (1, 2, 3, 4, 6, 8)
# Dumps with bytes past their last whole bank. 0x200 have the first mark, 1 has none.
CUT = [(name, banks, tail) for name in ("Mirrored", "Normal", "Page123")
       for banks in (0, 2, 4) for tail in (1, 0x200)]

# PPI port A, two bits for the slot of each 16KB page: the cartridge is in slot 2
# and the RAM in slot 3. The program is in the RAM of page 3, or of page 2 while
# the cartridge is in page 3.
RAM = 0xFF
CART_BELOW, CART_ABOVE = 0b11_10_10_10, 0b10_11_10_10
RAM_IN_PAGE_0 = 0b11_10_10_11

ORIGIN, RESULTS, STACK = 0xC000, 0xE000, 0xF000
COPY = 0x8000 - ORIGIN  # from a routine to its copy in page 2


def word(n):
    return bytes([n & 0xFF, n >> 8 & 0xFF])


def slots_for(address):
    return CART_ABOVE if address >= 0xC000 else CART_BELOW


BACK = bytes([0x3E, RAM, 0xD3, 0xA8])  # LD A,RAM; OUT (A8h),A
READ = b"\xd3\xa8\x7e\x4f" + BACK + b"\x79\xc9"  # OUT (A8h),A; LD A,(HL); LD C,A; ...; LD A,C; RET
WRITE = b"\xd3\xa8\x73" + BACK + b"\xc9"  # OUT (A8h),A; LD (HL),E; ...; RET
ROUTINES = ORIGIN + 0x10


def go(address, slots, routine):  # LD HL,address; LD A,slots; CALL
    at = ROUTINES + (0 if routine is READ else len(READ))
    if slots == CART_ABOVE:
        at += COPY
    return b"\x21" + word(address) + bytes([0x3E, slots, 0xCD]) + word(at)


def program(writes):
    marks = [page * BANK + mark for page in range(8) for mark in MARKS]
    look = b"".join(
        go(a, slots_for(a), READ) + bytes([0xFD, 0x77, n]) for n, a in enumerate(marks)  # LD (IY+n),A
    ) + b"\x01" + word(len(marks)) + b"\xfd\x09\xc9"  # LD BC,16; ADD IY,BC; RET
    looks = ROUTINES + len(READ) + len(WRITE)
    body = b"\xf3\x31" + word(STACK) + b"\xfd\x21" + word(RESULTS)  # DI; LD SP; LD IY
    body += b"\xcd" + word(looks)
    for address, value, slots in writes:
        body += bytes([0x1E, value]) + go(address, slots, WRITE) + b"\xcd" + word(looks)  # LD E,value
    start = looks + len(look)
    head = b"\xc3" + word(start)
    done = start + len(body)
    code = head.ljust(ROUTINES - ORIGIN, b"\0") + READ + WRITE + look + body + b"\x18\xfe"  # JR to itself
    assert ORIGIN + len(code) <= RESULTS
    return code, done


def writes_for(name, banks):
    """Writes all over the slot. The values name banks of the ROM, banks past its
    end, and what selects battery RAM."""
    pick = random.Random(f"{name} {banks}")
    writes = []
    for _ in range(WRITES):
        # Most of them where the mappers have their registers and battery RAM
        page = pick.choice((3, 3, pick.randrange(2, 6), pick.randrange(8)))
        address = page * BANK + pick.choice((0, 0x100, 0x800, 0x900, 0x1000, 0x1800, 0x1FFF))
        if name == "SuperLodeRunner" and pick.random() < 0.5:
            address = 0  # the one address it listens to
        value = pick.choice((pick.randrange(banks), pick.randrange(256), banks + pick.randrange(4),
                             0x10, 0x80 + pick.randrange(4)))
        slots = slots_for(address)
        if address < 0x4000 and pick.random() < 0.5:
            slots = RAM_IN_PAGE_0
        writes.append((address, value, slots))
    return writes


def stores_for(banks):
    """Each value that shows battery RAM on some cartridge, in every register, and
    then a store at every mark of 0x4000-0xBFFF."""
    writes = []
    for shows_sram in (banks, banks + 1, 0x80, 0x10):
        writes += [(register, shows_sram) for register in (0x6000, 0x6800, 0x7000, 0x7800)]
        stores = [page * BANK + mark for page in (2, 4, 5) for mark in MARKS]
        writes += [(address, 0x40 + len(writes) + n) for n, address in enumerate(stores)]
    return [(address, value, slots_for(address)) for address, value in writes]


def rom(banks, tail):
    image = bytearray((banks + 1) * BANK)
    for bank in range(banks + 1):
        for mark, flip in zip(MARKS, (0, 0x80)):
            image[bank * BANK + mark] = bank ^ flip
    return bytes(image[: banks * BANK + tail])


# The first starts before C-BIOS turns interrupts on, so the CPU is not in a HALT
TCL = """
set throttle off
set cases {%s}
set out [open {%s} w]
proc next {} {
    global cases out
    if {$cases eq {}} { close $out; exit }
    lassign [lindex $cases 0] type file code done size
    set cases [lrange $cases 1 end]
    cartb insert $file -romtype $type
    debug write ioports 0xA8 %d
    debug write_block memory %d [binary format H* $code]
    debug write_block memory %d [binary format H* $code]
    debug set_bp -once $done {} [list look $size]
    reg PC %d
}
proc look {size} {
    binary scan [debug read_block memory %d $size] H* seen
    puts $::out $seen
    next
}
after time 0.05 next
"""


def main():
    carts = [(name, banks, 0, writes_for(name, banks)) for name, sizes in CARTS for banks in sizes]
    carts += [
        (name, banks, 0, writes_for(name, banks) + stores_for(banks))
        for name, sizes in WITH_SRAM for banks in sizes
    ]
    carts += [(name, banks, 0, []) for name in PLAIN for banks in PLAIN_BANKS]
    carts += [(name, banks, tail, []) for name, banks, tail in CUT]
    each = 8 * len(MARKS)
    with tempfile.TemporaryDirectory() as folder:
        folder = pathlib.Path(folder)
        cases = []
        for name, banks, tail, writes in carts:
            file = folder / f"{name}-{banks}-{tail}.rom"
            file.write_bytes(rom(banks, tail))
            code, done = program(writes)
            cases.append(f"{{{name} {file} {code.hex()} {done} {each * (len(writes) + 1)}}}")
        script, result = folder / "look.tcl", folder / "result"
        script.write_text(TCL % (" ".join(cases), result, RAM, ORIGIN, ORIGIN + COPY, ORIGIN, RESULTS))
        subprocess.run(
            [sys.argv[1], "-machine", "C-BIOS_MSX1", "-script", script],
            check=True, stdout=sys.stderr, timeout=30, env={"HOME": str(folder), "PATH": "/usr/bin:/bin"},
        )
        seen = [bytes.fromhex(line) for line in result.read_text().split()]
    assert len(seen) == len(carts)
    version = subprocess.run([sys.argv[1], "--version"], capture_output=True, text=True).stdout
    print("#", version.splitlines()[0], "C-BIOS_MSX1, by cart_mappers_openmsx.py")
    for (name, banks, tail, writes), raw in zip(carts, seen):
        looks = [raw[n : n + each].hex(" ", 2).split() for n in range(0, len(raw), each)]
        if name == "ASCII8SRAM2":  # openMSX reads past the end of the 2KB there
            looks = [[page[:2] + "--" if n in (2, 3) else page for n, page in enumerate(look)] for look in looks]
        print(name, banks, *([f"{tail:x}"] if tail else []))
        print("  reset     ", *looks[0])
        for (address, value, slots), look in zip(writes, looks[1:]):
            print(f"  {address:04x} {value:02x} {slots:02x}", *look)


main()
