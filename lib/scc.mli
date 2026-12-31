(** Konami SCC: five 32-byte wavetable channels (openMSX 21.0
    src/sound/SCC.cc). The machine keeps this register state; the sound
    observer ({!Msx_audio}) reads it to synthesize and never writes it.

    Time is the Z80 T-state. Sample [k] is at T-state [32 k], counted from
    T-state 0, and a channel's count steps once a sample. A write at
    T-state [at] shows in {!output} from [at] on. *)

type t

(** Where the registers sit. [Real]: waveforms 1-4 at 0x00, periods and
    volumes at 0x80, deformation at 0xE0 (the SCC of Konami's MegaROMs).
    [Compatible]: as Real, with deformation at 0xC0 and waveform 5 readable
    at 0xA0. [Plus]: waveforms 1-5 at 0x00, periods and volumes at 0xA0,
    deformation at 0xC0; channel 5 has its own waveform. *)
type mode = Real | Compatible | Plus

val channels : int
(** 5. *)

val sample_cycles : int
(** 32: T-states per SCC sample. *)

val create : mode:mode -> t
(** Power-up at T-state 0: waveforms 0xFF, volumes 15, periods 0, every
    channel off and at byte 0, deformation 0. *)

val power_up : t -> unit
(** Back to power-up. An SCC-I ([Compatible] or [Plus]) returns to
    [Compatible]. The state does not depend on when: nothing counts or
    rotates until a period or deformation write, which takes its T-state. *)

val set_mode : t -> mode -> unit

val mode : t -> mode

val write : t -> at:int -> int -> int -> unit
(** [write t ~at a v]: register [a land 0xFF] of the CPU window takes [v]
    at T-state [at]. A period write restarts the channel's count at the
    first sample after [at], and its waveform too with deformation bit 5;
    from [at] to that sample the channel plays the byte it restarts at. *)

val read : t -> at:int -> int -> int
(** What the CPU reads at register [a land 0xFF] at T-state [at]: a
    waveform byte, turned by the rotation when deformation bits 6-7 ask;
    0xFF elsewhere. Reading the deformation register writes 0xFF to it. *)

(** {1 For the sound observer} *)

val position : t -> int -> int -> int
(** [position t ch k]: the waveform byte channel [ch] plays at sample [k]:
    the byte its count reached in the samples since its last period write,
    or the byte it restarted at for a sample before the first one after
    that write. *)

val output : t -> int -> int
(** [output t k]: sample [k] as the registers stand now, the enabled
    channels' bytes at {!position} summed, each [(byte * volume) asr 4]
    (-120..119 a channel).

    A stopped channel (period 8 or less) plays the level it latched at its
    last period write, as openMSX's does; waveform and volume writes do not
    reach it, and disabling it drops it to 0 until the next period write.

    openMSX latches a running channel's output when it steps to a byte: a
    volume or waveform change, or an enable, shows from its next step
    there. Here it shows from the write. The difference lasts at most one
    byte, period + 1 T-states. openMSX clears a disabled channel's latch
    at the next sample it renders; here a period write while disabled
    latches 0 at once, which differs only when the enable follows within
    the same 32 T-state sample. In exchange the output is a function of
    the registers and [k], which a sound observer started late can
    compute. *)

(** {1 Save state} *)

val write_state : State_codec.writer -> t -> unit
(** Waveforms, written and cut periods, volumes, enable mask, deformation,
    the deformation timer, each channel's anchor and latched level. Not
    the mode: the cartridge sets it. *)

val read_state : State_codec.reader -> t -> unit
