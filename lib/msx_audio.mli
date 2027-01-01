(** The MSX's sound as PCM: the PSG, the key click, MSX-MUSIC's YM2413, an
    FM-PAC's YM2413, a cartridge's Konami SCC, an MSX-AUDIO's Y8950 and a
    Moonsound's YMF278B mixed to one output rate.

    Time is the Z80's T-state counter, 3579545 a second. Every grid counts
    from T-state 0, never from the moment sound was turned on:
    - The PSG ticks every 16 T-states ({!Psg.tick_cycles}).
    - The key click is PPI port C bit 7, a 1-bit level that changes at the
      T-state of the port write that changes it.
    - Each YM2413 (MSX-MUSIC's, an FM-PAC's) and the Y8950 make sample [i]
      at T-state [72 i] and hold it until [72 (i + 1)]: one chip sample per
      72 of its clocks ({!Ym2413}, {!Opl}), and their clock is the Z80's.
    - The SCC makes sample [k] at T-state [32 k] and holds it until
      [32 (k + 1)] ({!Scc}).
    - The Moonsound's OPL3 makes sample [k] every 684 clocks of 33.8688
      MHz, its wave part every 768: each from the first T-state at or
      after [k x 13602271/188160] and [k x 715909/8820].
    - Output sample [j] is the level at T-state [(j + 1/2) * 3579545 / rate],
      the middle of its period.

    The mixed level is the PSG level, the YM2413's fourteen outputs summed,
    the key click at {!click_level} while it is high and so on, each held
    between its changes. The output is that level through a low-pass filter,
    a windowed sinc 24 samples long to each side: flat up to a third of
    [rate], half-way down at 0.4 of it, and about 60 dB down before the half
    from where a tone would fold back as another one. A sample is finished
    once the 25 after it have begun, half a millisecond at 49716 Hz, so {!take}
    ends that far before {!position}.

    From each sample goes the mean of the last 23 ms of them (1024 at 44100
    Hz, 1154 at 49716), itself among them: a PSG channel, whose level swings
    between 0 and its volume, swings around 0 here, and a level that holds
    that long comes out as 0.

    At [rate] {!clock_hz}, one sample a T-state, the level comes out as it is,
    unfiltered and with its mean, and nothing is held back.

    The module only listens. It copies the registers it starts from and
    gets every later write from the caller; it reads no clock and writes
    nothing back. *)

type t

val clock_hz : int
(** 3579545: Z80 T-states per second on an MSX. *)

val opll_cycles : int
(** 72: T-states per YM2413 sample. *)

val click_level : bool -> int
(** The key click's contribution to the mix, in units of 1/16128 of a PSG
    level: 0 while PPI port C bit 7 is low, 49938432 (49938432/16128 =
    3096.4 PSG units, 0.756 of a PSG channel at volume 15) while it is
    high. The ratio is openMSX 21.0's, as msx_audio.ml derives it. *)

type y8950 = {
  registers : Bytes.t;  (** the Y8950's 256 registers *)
  adpcm : Y8950_adpcm.t;  (** its ADPCM unit run up to the start ({!Y8950.adpcm_at}) *)
  periphery : Y8950.periphery;  (** its cartridge, which wires I/O pin 3 *)
}
(** An MSX-AUDIO as the mix starts from it. *)

type moonsound = {
  fm : Bytes.t;  (** the FM part's 512 registers ({!Moonsound.register_file}) *)
  wave : Ymf278.t;  (** its wave part; the mix keeps a {!Ymf278.copy} *)
}
(** A Moonsound as the mix starts from it. *)

val create :
  ?music:int array -> ?fmpac:int array -> ?y8950:y8950 -> ?scc:Scc.t * int ->
  ?moonsound:moonsound -> ?dac:int -> rate:int -> now:int -> psg:int array -> click:bool -> unit -> t
(** Sound from T-state [now] on. [psg] holds the PSG registers (R#0-R#13
    are read), [click] whether PPI port C bit 7 is high, [music] the 64
    registers of MSX-MUSIC's YM2413 and [fmpac] those of an FM-PAC's; a
    YM2413 not given is not mixed. MSX-MUSIC's weighs as a PSG level unit
    per output unit, the FM-PAC's 13/9 of that (openMSX's volumes 9000 and
    13000). [scc] is a cartridge's SCC and its weight, in 1/63 PSG level
    units per SCC level unit (see {!set_scc}). The PSG starts as
    {!Psg.create} has it at tick [now / 16]; each YM2413 as
    {!Ym2413.resume} has it at sample [now / 72], with keys held on
    silent. [y8950] is an MSX-AUDIO: the mix keeps its ADPCM unit and
    feeds it the same writes. Its FM part starts as {!Opl.create} has it
    at sample [now / 72], and weighs 12/21 of a PSG level unit per
    {!Opl.mix} unit (openMSX's volumes 12000 and 21000; see
    msx_audio.ml), the ADPCM unit's {!Y8950_adpcm.level} as two of those
    units, while its cartridge's I/O pin 3 lets them out
    ({!Y8950.output_enabled}). [moonsound] is a Moonsound: its OPL3
    starts as {!Opl3.create} has it at the sample that holds [now], its
    wave part as {!Ymf278_synth.create} has it at the sample after, and
    the mix keeps the wave part and feeds it the same writes. The mean of
    the OPL3's outputs A and B weighs 17/21 of a PSG level unit per unit,
    that of the wave part's left and right 17/168, each at the mix level
    of its side (F8h and F9h, 0 dB to -18 dB in 3 dB steps, -3 dB taken
    as 3/4; openMSX's volumes 17000 and 21000; see msx_audio.ml). [dac] is
    where a cartridge's DAC stands ({!dac_write}), 0 unless given. The first
    output sample is the first one that no change before [now] reaches, through
    the filter or the mean, some 24 ms on, so that it is the one a sound
    started earlier gives; it is sample 0 when [now] is 0, for nothing changed
    before. Raises [Invalid_argument] unless
    [0 < rate <= clock_hz], [now >= 0], [psg] has at least 14 entries,
    [music] and [fmpac], if given, have 64, [y8950], if given, 256 and
    [moonsound]'s FM part, if given, 512. *)

val render : t -> until:int -> unit
(** Mix the T-states from {!position} to [until]. Nothing happens when
    [until] is not after {!position}. *)

val position : t -> int
(** The first T-state not mixed yet. *)

val psg_write : t -> at:int -> int -> int -> unit
(** [psg_write t ~at r v]: the PSG register [r] takes [v] at T-state [at].
    Mixes up to [at] first. Raises [Invalid_argument] when [at] is before
    {!position}. *)

val click_write : t -> at:int -> bool -> unit
(** [click_write t ~at high]: PPI port C bit 7 is [high] from T-state [at]
    on. Mixes up to [at] first. Raises [Invalid_argument] when [at] is
    before {!position}. *)

val dac_write : t -> at:int -> int -> unit
(** [dac_write t ~at level]: the 8-bit DAC of a ROM cartridge puts out [level],
    in steps from its middle (-128..127), from T-state [at] on. A step weighs
    864/63 of a PSG level unit (openMSX's volumes 9000 and 21000). Mixes up to
    [at] first. Raises [Invalid_argument] when [at] is before {!position}. *)

val scc_write : t -> at:int -> unit
(** The SCC's registers change at T-state [at]: mix up to [at] first, then
    let the caller write {!Scc}. The mix takes the SCC's level again from
    its registers when it next renders. Raises [Invalid_argument] when [at]
    is before {!position}. *)

val set_scc : t -> at:int -> (Scc.t * int) option -> unit
(** From T-state [at] on, mix this SCC (a cartridge was plugged) or none.
    The weight is in 1/63 PSG level units per SCC level unit (-120..119 a
    channel). The mix only reads the SCC, and its level is a function of
    the SCC's registers and the sample index ({!Scc.output}), so a mix
    started late plays the same samples. *)

val opll_write : t -> at:int -> int -> int -> unit
(** [opll_write t ~at r v]: MSX-MUSIC's YM2413 register [r] takes [v] at
    T-state [at]. Mixes up to [at] first; the chip uses the value from its
    next sample on. Raises [Invalid_argument] when [at] is before
    {!position}, or when [t] was made without [music]. *)

val fmpac_write : t -> at:int -> int -> int -> unit
(** [fmpac_write t ~at r v]: the FM-PAC's YM2413 register [r] takes [v] at
    T-state [at], as {!opll_write} does for MSX-MUSIC's. Raises
    [Invalid_argument] when [at] is before {!position}, or without an
    FM-PAC ({!set_fmpac}). *)

val set_fmpac : t -> at:int -> int array option -> unit
(** From T-state [at] on, mix an FM-PAC's YM2413 starting from these 64
    registers (a cartridge was plugged), or none. The chip starts as
    {!create} starts one. *)

val y8950_write : t -> at:int -> int -> int -> unit
(** [y8950_write t ~at r v]: the Y8950's register [r] takes [v] at T-state
    [at]. Mixes up to [at] first; the chip uses the value from its next
    sample on. Raises [Invalid_argument] when [at] is before {!position},
    or without an MSX-AUDIO ({!set_y8950}). *)

val set_y8950 : t -> at:int -> y8950 option -> unit
(** From T-state [at] on, mix this MSX-AUDIO (a cartridge was plugged), or
    none. The chip starts as {!create} starts one. *)

val moonsound_write : t -> at:int -> int -> int -> unit
(** [moonsound_write t ~at r v]: the Moonsound's FM register [r]
    (000h-1FFh, as {!Moonsound.data_register} names it) takes [v] at
    T-state [at]. Mixes up to [at] first; the chip uses the value from its
    next sample on. Raises [Invalid_argument] when [at] is before
    {!position}, or without a Moonsound ({!set_moonsound}). *)

val moonsound_wave_write : t -> at:int -> int -> int -> unit
(** [moonsound_wave_write t ~at r v]: the Moonsound's wave register [r]
    (00h-FFh) takes [v] at T-state [at]. Mixes up to [at] first. A mix
    level (F8h, F9h) moves the level held at once; the wave part takes
    any other value from its next sample on. Raises [Invalid_argument]
    when [at] is before {!position}, or without a Moonsound. *)

val moonsound_wave_read : t -> int -> unit
(** The Moonsound's wave register [r] was read: R#6 moves the memory
    address of the copy the mix keeps, as it does the chip's. Raises
    [Invalid_argument] without a Moonsound. *)

val set_moonsound : t -> at:int -> moonsound option -> unit
(** From T-state [at] on, mix this Moonsound (one was plugged), or none.
    The chip starts as {!create} starts one. *)

val take : t -> Bytes.t
(** The output samples finished since the last [take], 16-bit signed little
    endian, mono. Until taken they stay in memory, 2 bytes each: about
    358 MB per hour of machine time at 49716 Hz. *)

val next_sample : t -> int
(** The index on the output grid of the next sample {!take} will return. *)

val clipped : t -> int
(** How many output samples so far fell outside the 16-bit range and were
    clipped to it. *)

val wav_header : rate:int -> data_bytes:int -> Bytes.t
(** The 44 bytes in front of {!take}'s samples in a WAV file: RIFF WAVE,
    PCM, mono, 16 bits, [rate] samples a second, [data_bytes] of samples.
    Raises [Invalid_argument] unless [0 < rate <= clock_hz] and [data_bytes]
    fits the header's 32-bit sizes (0 to 2^32 - 37). *)
