(** The MSX PSG (AY-3-8910 / YM2149) as a sound source: three square-wave
    tone channels, the noise generator, the envelope generator with its 16
    shapes, the mixer (R#7) and the logarithmic volume. R#14 and R#15 are
    the joystick ports; this module ignores them.

    Timing (MSX2 Technical Handbook, ASCII 1987, ch. 5 §1): the PSG clock
    fc is 1.7897725 MHz, the Z80's 3.579545 MHz halved. A tone of period TP
    sounds at fc / (16 TP), noise of period NP changes at fc / (16 NP), and
    one envelope ramp takes 256 EP / fc. Every change therefore falls on a
    tick of fc / 8, 16 Z80 T-states: a tone output flips every TP ticks, the
    noise register shifts every 2 NP ticks, the envelope steps every EP
    ticks. A period of 0 acts as 1 (NESdev wiki, "Sunsoft 5B audio", which
    measured the YM2149-derived 5B).

    The envelope has 32 steps per ramp as on the YM2149, and a channel's
    level comes from a 32-entry table of 1.5 dB steps; a fixed volume v is
    entry 2v + 1, and 0 is silence (NESdev wiki, same page). An AY-3-8910
    has 16 steps of 3 dB; the ramps last as long either way.

    The noise generator is a 17-bit shift register that feeds bit 0 xor bit
    3 into bit 16 and outputs bit 0 (taps 16 and 13 counted from the other
    end, same page). *)

type t

val tick_cycles : int
(** 16 Z80 T-states: one tick of fc / 8. Tick [k] is at T-state [16 k],
    counted from T-state 0. *)

val full_level : int
(** 4096: the level of one channel at volume 15 while its output is high.
    A channel's level is 0 or a {!volume_level}, never negative. *)

val volume_level : int -> int
(** The volume table: [volume_level l] for [l] 0-31 is
    [round (full_level * 10 ** (-1.5 * (31 - l) / 20))], and 0 for [l = 0].
    Raises [Invalid_argument] outside 0-31. *)

val envelope_level : shape:int -> int -> int
(** [envelope_level ~shape p] is the envelope's volume (0-31) [p] steps
    after R#13 was written with [shape] (its low four bits: CONT, ATT, ALT,
    HOLD). The first ramp rises (ATT) or falls; after it CONT = 0 holds 0,
    HOLD holds the ramp's end level (inverted by ALT), and otherwise the
    ramp repeats, turning round each time with ALT. *)

val create : tick:int -> int array -> t
(** [create ~tick regs] is the PSG after tick [tick] as it would be had
    registers R#0-R#13 held [regs.(0)]-[regs.(13)] since tick 0 with the
    envelope started at tick 0: tone channel [c] has counted [tick mod P]
    and flipped [tick / P] times from low, the noise register has shifted
    [tick / (2 NP)] times from 1, and the envelope is [tick / EP] steps in.
    Raises [Invalid_argument] when [regs] has fewer than 14 entries or
    [tick < 0]. *)

val write : t -> int -> int -> unit
(** [write t r v] writes register [r] between two ticks. The level changes
    at once; a new period counts from the counter's present value, so a
    period below it flips at the next tick, as the counter's [>=] does.
    Writing R#13 restarts the envelope at step 0, whatever the value.
    Registers outside R#0-R#13 are ignored. *)

val tick : t -> unit
(** Advance one tick. *)

val level : t -> int
(** The sum of the three channels' levels now: 0 to [3 * full_level]. *)

val channel_level : t -> int -> int
(** The level of channel [c] (0-2) now. *)
