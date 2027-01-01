"""boot.exe --cart-sram: a cartridge's battery RAM goes from run to run in a file."""

from pathlib import Path
import subprocess
import sys
import tempfile

SEGMENTS = 16  # 128KB: bank bit 0x10 selects the battery RAM
SRAM_SIZE = 0x2000


def firmware(directory):
    directory.mkdir()
    # Slot 2 in pages 1 and 2, battery RAM in the window at 0x8000, then add
    # one to its first byte and stop there.
    program = bytes.fromhex(
        "f3 3e 28 d3 a8 3e 10 32 00 70 3a 00 80 3c 32 00 80 18 fe"
    )
    (directory / "cbios_main_msx2.rom").write_bytes(program.ljust(0x8000, b"\0"))
    for name in ("cbios_logo_msx2.rom", "cbios_sub.rom"):
        (directory / name).write_bytes(bytes(0x4000))


def main(boot):
    with tempfile.TemporaryDirectory() as scratch:
        scratch = Path(scratch)
        firmware(scratch / "roms")
        cart = scratch / "cart.rom"
        cart.write_bytes(bytes(SEGMENTS * 0x2000))
        sram = scratch / "cart.sram"

        def run(*arguments):
            return subprocess.run(
                [boot, "--roms", scratch / "roms", "--no-msx-music", "--frames", "2",
                 "--out", scratch / "frame", *arguments],
                capture_output=True, text=True, timeout=120,
            )

        def with_cart(mapper):
            return run("--cart", cart, "--cart-mapper", mapper, "--cart-sram", sram)

        for stored in (0x00, 0x01):  # a new cart's RAM is 0xFF, and one more wraps
            result = with_cart("ascii8sram8")
            assert result.returncode == 0, result.stderr
            assert sram.read_bytes() == bytes([stored]) + b"\xff" * (SRAM_SIZE - 1)

        def refused(result, why):
            assert result.returncode != 0 and why in result.stderr, (result.returncode, result.stderr)

        kept = sram.read_bytes()
        refused(with_cart("koei"), "8192 bytes")
        refused(with_cart("ascii8"), "no battery RAM")
        refused(run("--cart-sram", sram), "needs --cart")
        assert sram.read_bytes() == kept, "a refused run leaves the file alone"
        sram.unlink()
        refused(with_cart("ascii8"), "no battery RAM")
        assert not sram.exists(), "a refused run makes no file"
    print("boot_cart_sram_test: all pass")


main(Path(sys.argv[1]).resolve())
