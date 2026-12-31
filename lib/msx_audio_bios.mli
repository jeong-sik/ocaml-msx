(** The memory of a Panasonic FS-CA1, the MSX-AUDIO cartridge that holds
    the MSX-AUDIO BIOS: a 128KB ROM in four banks of 32KB, 4KB of RAM, and
    two registers. It answers in all four pages of its slot (openMSX 21.0
    share/extensions/Panasonic_FS-CA1.xml and src/sound/Y8950Periphery.cc,
    read for behaviour):

    - The CPU address keeps its low 15 bits: 0x0000-0x7FFF shows the bank
      register's 32KB bank, and 0x8000-0xFFFF shows it again.
    - In bank 0 the top 4KB of each 16KB (0x3000-0x3FFF, 0x7000-0x7FFF,
      ...) is the RAM, and the ROM bytes under it do not show.
    - A write to 0x7FFE (or a mirror of it) picks the bank (bits 0-1); one
      to 0x7FFF turns on the Y8950's ports 0xC0/0xC1 (bit 0) and
      0xC2/0xC3 (bit 1). Either write also lands in the RAM when bank 0
      shows there.

    At power-on the bank is 0, both port pairs are off and the RAM holds
    0xFF (measured in openMSX 21.0 before the BIOS ran). The ROM is
    copyrighted and not in this repository: the caller gives it. *)

type t

val rom_size : int
(** 0x20000: four banks of 32KB. *)

val create : Bytes.t -> (t, string) result
(** The cartridge at power-on with this ROM (copied); an error unless the
    ROM is {!rom_size} bytes. *)

val read : t -> int -> int
(** The byte at a CPU address, 0x0000-0xFFFF. *)

val write : t -> int -> int -> unit
(** [write t a v]: the CPU writes [v] at [a]. *)

val c0_ports : t -> bool
(** Ports 0xC0/0xC1 reach the Y8950. *)

val c2_ports : t -> bool
(** Ports 0xC2/0xC3 reach the Y8950. *)

(** {1 Save state} *)

val write_state : State_codec.writer -> t -> unit
val read_state : State_codec.reader -> t
(** Refuses a ROM or RAM of another size, a bank above 3 and port bits
    other than 0 and 1. *)
