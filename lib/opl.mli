(** The FM part of the Y8950 (MSX-AUDIO), an OPL (YM3526) with the same
    voice registers: 18 operators in 9 channels, FM and additive
    connection, feedback, the sine wave, the envelope with its rate table,
    key scaling of rate and level, tremolo and vibrato, and the rhythm
    mode's five drums. CSM speech mode is not made.

    Ported from ocaml-dos lib/dos_opl_synth.ml (same author, MIT), which
    was written from the YM3812 Application Manual's tables and the die
    analyses of the OPL family (Gambrell and Niemitalo, "OPLx
    decapsulated"), and checked against ymfm's samples there. The Y8950
    is a YM3526 inside, and waveform select came with the YM3812 (its
    register 01h bit 5), so every operator plays the sine, as openMSX
    21.0's Y8950.cc has one sine table and no waveform register.

    Everything is integers in the chip's own units ({!Opl_tables}). The
    chip makes one sample per 72 clocks (49716 Hz on an MSX); [sample]
    makes one, and the caller decides when.

    This is sound, not machine state: the machine keeps the registers
    ({!Y8950}) and a synthesizer copies them when sound starts. *)

type t

val registers : int
(** 256: registers 00h-FFh. *)

val outputs : int
(** 14: the nine melody channels, then bass drum, hi-hat, snare drum, tom-tom
    and top cymbal, in {!Ym2413}'s order. *)

val create : tick:int -> registers:Bytes.t -> t
(** A synthesizer about to make the chip's sample [tick], counted from
    T-state 0 (the T-state over 72), whose registers hold [registers] (256
    bytes, copied). The envelope's step pattern, both LFOs and the noise
    run on the sample index, so a note written from then on makes the same
    samples as in a synthesizer started earlier.

    What came before [tick] is not known. Every envelope is at its
    quietest and in release. A channel whose key-on bit is already set
    counts as held, so it sounds only after a key-off and a new key-on. An
    operator counts its phase from [tick] until its next key-on; rhythm
    mode's hi-hat, snare and cymbal read the phases of the hi-hat's and
    the cymbal's operators, so those three match an earlier start only
    once both operators have been keyed. Raises [Invalid_argument] for a
    negative [tick] or [registers] of another length. *)

val write : t -> int -> int -> unit
(** [write t r v]: register [r] (00h-FFh) takes [v] from the next
    {!sample} on. A key-on bit that rises starts the attack and puts the
    operator's phase at 0; one that falls starts the release. *)

val register : t -> int -> int
(** The value register [r] last took. *)

val sample : t -> unit
(** Makes the next sample and moves every phase, envelope and LFO on by
    one sample. *)

val output : t -> int -> int
(** The last sample of output [i], before the DAC. A melody channel stays
    within -4084..4084; a drum comes out twice as loud, as the chip has it.
    Melody channels 6-8 read 0 in rhythm mode, and the drums read 0
    outside it. *)

val mix : t -> int
(** The last sample: the outputs summed, held to the 16-bit range, as the
    chip sends it to its DAC: a 10-bit mantissa with its sign and a 3-bit
    exponent (manual 3-4), so it keeps its top 10 bits. 0 before the
    first {!sample}. *)
