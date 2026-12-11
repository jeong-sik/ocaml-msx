(** The MSX's sound as PCM: the PSG and MSX-MUSIC's YM2413 mixed to one
    output rate.

    Time is the Z80's T-state counter, 3579545 a second. Every grid counts
    from T-state 0, never from the moment sound was turned on:
    - The PSG ticks every 16 T-states ({!Psg.tick_cycles}).
    - The YM2413 makes sample [i] at T-state [72 i] and holds it until
      [72 (i + 1)]: one chip sample per 72 of its clocks ({!Ym2413}), and
      its clock is the Z80's.
    - Output sample [j] covers T-states [b j] to [b (j + 1)], where
      [b j = j * 3579545 / rate] (integer division).

    An output sample is the average of the mixed level over its T-states:
    the PSG level plus the YM2413's fourteen outputs summed, each held
    between its changes. This is resampling with a box filter, not a
    pass-through. At [rate] 49716 an output sample is 71 or 72 T-states
    long, so it averages the one or two YM2413 samples it overlaps by the
    T-states it shares with each. A PSG tone faster than half the output
    rate is averaged, not removed, and folds back as a quieter alias.

    The module only listens. It copies the registers it starts from and
    gets every later write from the caller; it reads no clock and writes
    nothing back. *)

type t

val clock_hz : int
(** 3579545: Z80 T-states per second on an MSX. *)

val opll_cycles : int
(** 72: T-states per YM2413 sample. *)

val create : rate:int -> now:int -> psg:int array -> opll:int array -> t
(** Sound from T-state [now] on. [psg] holds the PSG registers (R#0-R#13
    are read), [opll] the 64 YM2413 registers. The PSG starts as
    {!Psg.create} has it at tick [now / 16]; the YM2413 as {!Ym2413.resume}
    has it at sample [now / 72], with keys held on silent. The first output
    sample is the first one that starts at or after [now]: the one [now]
    falls inside would cover cycles before sound began, and is dropped.
    Raises [Invalid_argument] unless [0 < rate <= clock_hz], [now >= 0],
    [psg] has at least 14 entries and [opll] has 64. *)

val render : t -> until:int -> unit
(** Mix the T-states from {!position} to [until]. Nothing happens when
    [until] is not after {!position}. *)

val position : t -> int
(** The first T-state not mixed yet. *)

val psg_write : t -> at:int -> int -> int -> unit
(** [psg_write t ~at r v]: the PSG register [r] takes [v] at T-state [at].
    Mixes up to [at] first. Raises [Invalid_argument] when [at] is before
    {!position}. *)

val opll_write : t -> at:int -> int -> int -> unit
(** [opll_write t ~at r v]: the YM2413 register [r] takes [v] at T-state
    [at]. Mixes up to [at] first; the chip uses the value from its next
    sample on. Raises [Invalid_argument] when [at] is before {!position}. *)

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
