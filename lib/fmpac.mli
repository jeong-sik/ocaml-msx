(** FM-PAC (Panasoft SW-M004): a YM2413, a ROM in 16KB banks and the PAC's
    8190 bytes of SRAM on one cartridge (openMSX 21.0
    src/sound/MSXFmPac.cc). The cartridge answers in page 1 of its slot.

    0x7FF4/0x7FF5 write the YM2413's register number and data. 0x7FF6
    keeps bits 0 and 4: bit 0 lets ports 0x7C/0x7D reach the YM2413 too,
    bit 4 clears and locks the SRAM registers. 0x7FF7 picks the ROM bank
    (bits 0-1). 0x5FFE = 0x4D and 0x5FFF = 0x69 open the SRAM at
    0x4000-0x5FFD; closed, page 1 reads the ROM bank. 0x7FF6 and 0x7FF7
    read back either way.

    The ROM is the caller's; none ships with this core. *)

type t

val create : ?sram:Bytes.t -> Bytes.t -> (t, string) result
(** [create ?sram rom]: an FM-PAC at reset (enable 0, bank 0, SRAM
    closed, YM2413 registers 0). [rom] is copied and must be 16KB, 32KB or
    64KB; a shorter one repeats over the four banks. [sram] (8190 bytes,
    0xFF when not given) is shared with the caller, who may keep it in a
    file ({!Pac.file_of_sram}). Raises [Invalid_argument] for an [sram] of
    another size. *)

val read : t -> int -> int
(** Read an address of page 1 (0x4000-0x7FFF). *)

val write : t -> int -> int -> unit
(** Write an address of page 1 other than 0x7FF5 ({!is_data}), which the
    machine routes to the YM2413 with {!set_register}. Raises
    [Invalid_argument] for 0x7FF5. *)

val is_data : int -> bool
(** The address is 0x7FF5 (or its mirror in page 1's offset). *)

val ports_enabled : t -> bool
(** Bit 0 of 0x7FF6: ports 0x7C/0x7D reach this YM2413. *)

val latch : t -> int
(** The register number 0x7FF4 (or port 0x7C) last took. *)

val set_latch : t -> int -> unit

val set_register : t -> int -> int -> unit
(** [set_register t r v]: YM2413 register [r], already
    {!Ym2413.canonical}, takes [v]. *)

val registers : t -> int array
(** The YM2413's 64 registers as written. Shared; do not write. *)

val sram : t -> Bytes.t

val write_state : State_codec.writer -> t -> unit
(** The ROM, the SRAM, both SRAM registers, enable, bank, the YM2413 latch
    and registers. *)

val read_state : State_codec.reader -> t
(** Refuses a ROM or SRAM of another size and SRAM registers set while
    0x7FF6 bit 4 locks them. *)
