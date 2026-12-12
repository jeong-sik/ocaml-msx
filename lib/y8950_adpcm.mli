(** The Y8950's ADPCM unit (MSX-AUDIO): 256KB of sample memory, registers
    07h-12h, playback from that memory or from bytes the CPU writes, and
    the flags it raises. The machine's {!Y8950} keeps one unit and turns
    its flags into status bits; the sound observer keeps a copy and takes
    its output.

    Sources. Playback, register 07h and the data port 0Fh (play_step,
    write_control, write_data and read_data in y8950_adpcm.ml) come from
    Yamaha's documents: the YM2608 (OPNA) Application Manual, whose ADPCM
    registers 00h-0Bh are the Y8950's 07h-12h, and the Y8950 data sheet.
    What those documents leave open is fitted to openMSX 21.0's recorded
    output (test/y8950/adpcm_openmsx.txt), run as a black-box oracle. The
    rest of the module follows openMSX 21.0 src/sound/Y8950Adpcm.cc, read
    for behaviour.

    Time is the Z80 T-state. The unit runs one step a chip sample, every
    72 T-states from T-state 0; step [k] runs at T-state [72 k].

    Addresses count nibbles. Start (09h, 0Ah) and stop (0Bh, 0Ch) take a
    16-bit register value [v] as nibble [8 v] and [8 v + 7]: four bytes a
    unit. Register 08h bit 1 cuts memory addresses to 16 bits (64KB), bit
    0 puts a ROM in place of the memory, which reads 0 and takes no
    writes. Every byte of memory reads 0xFF at power-on.

    Register 07h picks what the unit does (bits 7-5, START, REC, MEMORY):
    - 0x20, memory read: register 0Fh reads two dummy bytes (the last byte
      written to 0Fh), then the memory from start, buffer ready set at each
      read; past stop it reads 0 and sets end of sample.
    - 0x60, memory write: each 0Fh write stores a byte from start, sets
      buffer ready, and past stop sets end of sample and wraps to start.
    - 0xA0, play the memory from start to stop; end of sample at the last
      nibble, then again from start with REPEAT (bit 4), or the unit stops:
      its own copy of 07h turns 0 and PCM BSY stays set.
    - 0x80, play the bytes the CPU writes to 0Fh: buffer ready is set when
      the unit takes a byte and cleared by the next write.
    Bit 0 (RESET) clears the mode, bit 3 (SP-OFF) mutes the output. A
    write with START sets PCM BSY, one without clears it.

    Playback adds DELTA-N (10h, 11h) to a 16-bit step each sample and
    decodes a nibble at each carry: Yamaha's delta-T ADPCM, with the
    manual's level and step size rules (Table 5-1). Between carries the
    output moves in a straight line toward the midpoint of the last two
    decoded levels, scaled by ENVELOPE CONTROL (12h, 0-255). The manual
    names only linear interpolation; that form is the one fitted to the
    recorded output. *)

type t

type flag = Eos | Buf_rdy | Pcm_bsy

type flags = { set : flag -> unit; reset : flag -> unit }
(** Where the unit's flag changes go. *)

val no_flags : flags
(** Changes dropped: the sound observer's copy. *)

val ram_size : int
(** 0x40000: 256KB, as openMSX's generic MSX-AUDIO (share/extensions/
    audio.xml). *)

val tick_cycles : int
(** 72: T-states a step. *)

val create : unit -> t
(** The unit after reset (openMSX Y8950Adpcm::reset): idle, start 0, stop
    7, DELTA-N 0, envelope 255, 18-bit addresses, memory all 0xFF. The
    caller sets buffer ready. *)

val copy : t -> t

val sync : t -> at:int -> flags -> unit
(** Runs every step up to T-state [at]. *)

val write : t -> at:int -> flags -> int -> int -> unit
(** [write t ~at flags r v]: register [r] takes [v] at T-state [at], after
    the steps before it. Registers outside 07h-12h change nothing. *)

val read_data : t -> at:int -> flags -> int
(** Register 0Fh read at T-state [at]: memory data in memory read mode,
    else 0. *)

val read_output : t -> at:int -> flags -> int -> int
(** [read_output t ~at flags r]: register 13h (bits 8-15 of the output
    before it is scaled down) or 14h (bits 16-23) at T-state [at]. *)

val buffer_ready_on_flag_write : t -> bool
(** Whether a write to register 04h sets buffer ready: the unit idles or
    moves memory data (openMSX Y8950Adpcm::resetStatus). *)

val next_flag : t -> (flag * int) option
(** The flag the unit sets by itself next and its T-state, as the unit
    stands: end of sample while it plays the memory, buffer ready while it
    plays the CPU's bytes; [None] while it does not play. It is the step
    that takes the last nibble or the byte. openMSX 21.0 wakes up for end
    of sample one nibble later (Y8950Adpcm::schedule counts one nibble
    more) and for buffer ready not at all, so there the flag shows when
    something next reads or writes the chip. *)

val level : t -> int
(** The output of the last step (openMSX's Y8950Adpcm::calcSample): 0 when
    that step did not play or SP-OFF is set. A full-scale level at
    envelope 255 gives -2048..2047 while DELTA-N holds; a DELTA-N lowered
    in the middle of a nibble lets it run past that, as in openMSX. *)

(** {1 Save state} *)

val write_state : State_codec.writer -> t -> unit
val read_state : State_codec.reader -> at:int -> t
(** The unit saved in a machine at T-state [at]. Refuses values out of
    their registers' ranges, a unit run past [at], and memory of another
    size. *)
