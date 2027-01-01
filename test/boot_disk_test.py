"""boot.exe --disk enters the boot sector itself; --disk-real leaves it to the ROM."""

from pathlib import Path
import os
import re
import subprocess
import sys
import tempfile

BOOT_ENTRY = 0x1E  # where a disk ROM enters the sector it put at 0xC000
LOOP = 0x80


def write_firmware(directory):
    directory.mkdir()
    # DI, then a loop at 0x0001: this BIOS boots no disk by itself.
    (directory / "cbios_main_msx2.rom").write_bytes(b"\xf3\x18\xfe".ljust(0x8000, b"\0"))
    for name in ("cbios_logo_msx2.rom", "cbios_sub.rom"):
        (directory / name).write_bytes(bytes(0x4000))


def disk_image():
    image = bytearray(720 * 1024)
    image[BOOT_ENTRY : BOOT_ENTRY + 3] = b"\xc3\x80\xc0"  # JP 0xC080
    image[LOOP : LOOP + 2] = b"\x18\xfe"
    return bytes(image)


def main(boot):
    with tempfile.TemporaryDirectory() as scratch:
        scratch = Path(scratch)
        write_firmware(scratch / "roms")
        disk = scratch / "game.dsk"
        disk.write_bytes(disk_image())
        rom = scratch / "disk.rom"
        rom.write_bytes(b"AB\x10\x40".ljust(0x4000, b"\xc9"))

        def last_pc(*options):
            result = subprocess.run(
                [boot, "--roms", scratch / "roms", "--no-msx-music", "--frames", "2",
                 "--disk", disk, "--out", scratch / "frame", *options],
                capture_output=True, text=True, timeout=120,
                env={**os.environ, "DISK_ROM": str(rom)},
            )
            assert result.returncode == 0, result.stderr
            return int(re.search(r"^frames=2 pc=([0-9a-f]{4}) ", result.stdout, re.M)[1], 16)

        assert last_pc() == 0xC000 + LOOP, "the boot sector runs"
        assert last_pc("--disk-real") == 0x0001, "a real ROM's BIOS is left to boot"
    print("boot_disk_test: all pass")


main(Path(sys.argv[1]).resolve())
