(** The Y8950 (MSX-AUDIO) as the machine sees it: the register file, the
    address latch, the two timers, the status register and its IRQ line,
    and the four I/O pins (openMSX 21.0 src/sound/Y8950.cc, MSXAudio.cc,
    Y8950Periphery.cc, EmuTimer.cc). The machine keeps this state; the
    sound observer ({!Msx_audio}) gets every register write with its
    T-state and synthesizes from its own copy ({!Opl}).

    Port 0xC0 written latches a register number; read, it gives the
    status. Port 0xC1 writes and reads the latched register. Every register
    reads back the value last written, except 04h (a write with bit 7 set
    clears the flags and is not kept), 05h (the music keyboard: none is
    plugged, so 0xFF), 0Fh, 13h and 14h (the ADPCM unit's data and output,
    {!Y8950_adpcm}), 1Ah (the A/D converter, 0xFF), 16h and 17h (bits 6-7
    and 0-2 kept) and 19h (the I/O pins).

    Time is the Z80 T-state; the chip's clock is the Z80's. Timer 1 counts
    every 288 T-states (4 chip samples, 80.5 us), timer 2 every 1152 (322
    us). A timer started at T-state [s] with register value [v] overflows
    at [s + (256 - v) * period], then every [(256 - v) * period] with the
    value it holds at each overflow. Started and stopped by register 04h,
    as openMSX's EmuTimer counts from the write.

    Status (openMSX Y8950::peekStatus): bit 7 IRQ, bit 6 timer 1, bit 5
    timer 2, bit 4 end of sample, bit 3 buffer ready, bit 0 ADPCM busy;
    bits 1 and 2 always read 1, which tells a Y8950 from a YM3526. Register
    04h with bit 7 clear takes bits 3-6 as masks: a masked flag is still
    set but reads 0 and raises no IRQ. The next such write keeps it when
    it unmasks the flag, which then shows, and clears it when the flag
    stays masked (openMSX changeStatusMask). With bit 7 set, 04h clears
    the flags instead. The IRQ line is low (active)
    while an unmasked flag is set.

    Registers 07h-12h also go to the ADPCM unit ({!Y8950_adpcm}), which
    sets and clears end of sample, buffer ready and ADPCM busy; its next
    flag can pull the line as a timer's overflow does. *)

type t

val registers : int
(** 256: registers 00h-FFh. *)

type periphery =
  | Music_module  (** a Philips NMS-1205, or openMSX's ROM-less "audio" extension *)
  | Panasonic  (** a Panasonic FS-CA1, the cartridge with the MSX-AUDIO BIOS *)
(** The cartridge around the chip. It decides what the I/O pins do
    ({!output_enabled}) and what 19h reads on pins set as inputs: the
    Music Module gives pin 3 1, the FS-CA1 gives every pin 0 (its pin 2,
    the switch that starts the BIOS's own software, is off). *)

val create : ?periphery:periphery -> unit -> t
(** The chip after reset (openMSX Y8950::reset): every register 0 but 04h
    (0x18) and 19h (0x0F), both timers stopped at value 0, the buffer ready
    flag set, no mask, the IRQ line high. [periphery] is [Music_module]
    unless given. *)

val periphery : t -> periphery

val write_address : t -> int -> unit
(** Port 0xC0: latch the register number. *)

val latch : t -> int

val write_data : t -> at:int -> int -> unit
(** Port 0xC1: the latched register takes the value at T-state [at]. *)

val read_status : t -> at:int -> int
(** Port 0xC0 read at T-state [at]. *)

val read_data : t -> at:int -> int
(** Port 0xC1 read at T-state [at]. *)

val irq_from : t -> int
(** The first T-state at which the IRQ line is low, as the chip stands:
    at or before now when it is low already, [max_int] when no running
    timer can raise it. A register write can move it. *)

val register : t -> int -> int
(** The value register [r] last took. *)

val register_file : t -> Bytes.t
(** The 256 registers as written. Shared; do not write. *)

val reg_io_control : int
(** 18h: which I/O pins are outputs. *)

val reg_io_data : int
(** 19h: what the output pins drive. *)

val output_enabled : periphery -> int -> int -> bool
(** [output_enabled periphery io_control io_data]: whether the cartridge
    lets the chip's sound out. I/O pin 3 gates it: high lets it out on the
    Music Module (openMSX MusicModulePeriphery, where pin 3 read as an
    input is 1), low on the FS-CA1 (openMSX PanasonicAudioPeriphery). *)

val adpcm_at : t -> at:int -> Y8950_adpcm.t
(** A copy of the ADPCM unit run up to T-state [at]; the chip's own unit
    and status stay as they are. *)

(** {1 Save state} *)

val write_state : State_codec.writer -> t -> unit
(** The registers, the latch, the status and its mask, and the T-state of
    each timer's next overflow. Whether a timer runs is its start bit in
    R#4. *)

val read_state : State_codec.reader -> periphery:periphery -> t
(** The chip in this cartridge. Refuses a status whose IRQ bit disagrees with its flags and mask, a
    mask outside bits 3-6 and a negative overflow T-state. *)

val write_adpcm_state : State_codec.writer -> t -> unit
(** The ADPCM unit ({!Y8950_adpcm.write_state}): format 15. *)

val read_adpcm_state : State_codec.reader -> t -> at:int -> unit
(** Replaces the chip's ADPCM unit with the one read (format 15), saved in
    a machine at T-state [at]. *)
