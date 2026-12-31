(** The Moonsound's YMF278B wave part (OPL4) as the machine sees it: 256
    registers, a 4 MB memory space and the wave header each of its 24
    slots loaded. openMSX 21.0's YMF278.cc and MSXMoonSound.cc are the
    reference (GPL, read for behaviour only), except for the memory map.
    Port timing, the NEW2 gate and the status bits are {!Moonsound}'s; the
    sound is {!Ymf278_synth}'s.

    - Memory: the YRW801 ROM (2 MB, optional) at 000000h-1FFFFFh, read
      as FFh without it. With R#2 bit 1 clear, a 512 KB SRAM at
      200000h-27FFFFh and a 128 KB SRAM at 280000h-2FFFFFh, seen four
      times. With it set, the 512 KB SRAM's first 128 KB at
      380000h-39FFFFh and the 128 KB SRAM at 3A0000h-3BFFFFh. Everything
      else reads FFh. Addresses wrap at 4 MB. Only the SRAMs take
      writes. This follows the datasheet's chip-select table and the
      Moonsound's wiring, not openMSX's map (no copies of the 128 KB at
      2A0000h-2FFFFFh, and in mode 1 the 512 KB SRAM whole at
      380000h-3FFFFFh).
    - R#3-R#5 set the memory address (R#3 keeps 6 bits; the address
      changes on the R#5 write). With R#2 bit 0 set, R#6 writes and
      reads the memory there and moves on one byte; without, a write is
      dropped and a read gives FFh, and the address stays.
    - R#2 reads with 001 in bits 7-5 (the device ID).
    - A write to 08h-1Fh (a slot's wave number, bit 8 in 20h-37h) loads
      the wave's 12-byte header: bytes 0-6 are the sample, bytes 7-11
      overwrite the slot's registers in 80h-F7h. Wave numbers from 384
      read their header from the table at R#2 bits 2-4 x 512 KB, when
      those bits are not 0.

    All of it is machine state: the save state carries it whether or not
    sound is on, and the sound starts from a {!copy}. *)

type rom

val rom_size : int
(** 2097152: the YRW801's 2 MB. *)

val rom_of_bytes : Bytes.t -> (rom, string) result
(** A copy of [b], refused unless it is {!rom_size} bytes. *)

type t

val registers : int
(** 256 *)

val slots : int
(** 24 *)

val ram_size : int
(** 655360: the Moonsound's 512 KB and 128 KB SRAMs (openMSX's
    moonsound.xml gives it 640 KB). *)

val reg_fm_mix : int
(** F8h: the FM part's mix level, bits 0-2 left (output A) and 3-5 right
    (output B), each 0 dB, -3, -6, .. -18 dB and off. *)

val reg_wave_mix : int
(** F9h: the wave part's mix level, alike. *)

val create : ?rom:rom -> unit -> t
(** Power-on, as openMSX resets the chip: the SRAMs 0, every register 0
    written from F7h down, so that each slot loads wave 0's header (from
    the ROM, or FFh bytes without one), then F8h 1Bh (-9 dB). *)

val copy : t -> t
(** Registers, headers, address and SRAMs copied; the ROM shared (nothing
    writes it). *)

val write : t -> int -> int -> unit
(** [write t r v]: register [r] (0-FFh) takes [v], as above. *)

val read : t -> int -> int
(** Register [r] as port 0x7F reads it: R#2 with its device ID, R#6 from
    memory (moving the address), any other as last written. *)

val register : t -> int -> int
(** Register [r] as last written, with no side effect. *)

val slot_register : int -> int -> int
(** [slot_register group slot]: the register of [slot] (0-23) in [group]
    (0-9), [08h + 24 x group + slot]. *)

val memory : t -> int -> int
(** The byte at a memory address (taken modulo 4 MB), with no side
    effect. *)

val address : t -> int
(** The memory address R#6 reaches next. *)

val has_rom : t -> bool

val sample_bits : t -> int -> int
(** [sample_bits t slot]: the sample format the slot's header gave: 0 8
    bits, 1 12 bits, 2 16 bits, 3 none. *)

val sample_start : t -> int -> int
(** The header's 22-bit start address. *)

val sample_loop : t -> int -> int
(** The header's loop point, in samples from the start. *)

val sample_end : t -> int -> int
(** The header's end word: the sample ends where the position plus this
    word reaches 10000h. *)

val write_state : State_codec.writer -> t -> unit

val read_state : State_codec.reader -> t
(** Reads what {!write_state} wrote. Fails on a register file, header
    block or SRAM of another size, R#3 with bits 6-7 set, an address past
    4 MB, or a ROM of neither 0 nor {!rom_size} bytes. *)
