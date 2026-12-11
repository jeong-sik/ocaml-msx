(** The YMF262 (OPL3), the FM part of the Moonsound's YMF278B: 36
    operators in 18 channels, the second nine from the second bank of
    registers (100h-1F5h). In OPL3 mode (105h bit 0) E0h-F5h pick one of
    eight waveforms, and C0h bits 4 and 5 send a channel to output A
    (left) and B (right); outside it there are four waveforms and every
    channel goes to both outputs. 104h bits 0-5 join channels 0+3, 1+4,
    2+5, 9+12, 10+13, 11+14 into 4-operator channels in either mode: the
    first channel's A0h and B0h play and key all four operators, and the
    second channel's C0h bits route them. Writing 104h or 105h starts and
    stops no note. Outputs C and D (C0h bits 6 and 7) are not wired on a
    Moonsound. The envelope, the LFOs, rhythm mode and the noise are the
    OPL2's. CSM speech mode is not made.

    Ported from ocaml-dos lib/dos_opl_synth.ml (same author, MIT), which
    was written from the YM3812 Application Manual's tables, the YMF262
    datasheet and the die analyses of the OPL family (Gambrell and
    Niemitalo, "OPLx decapsulated"), and checked against ymfm's YMF262
    samples there and here (test/opl3_test.ml).

    Everything is integers in the chip's own units ({!Opl_tables}). The
    chip makes one sample per 684 clocks of the YMF278B's 33.8688 MHz
    (49516 Hz); [sample] makes one, and the caller decides when.

    This is sound, not machine state: the machine keeps the registers
    ({!Moonsound}) and a synthesizer copies them when sound starts. *)

type t

val registers : int
(** 512: registers 000h-1FFh, the second bank from 100h. *)

val create : tick:int -> registers:Bytes.t -> t
(** A synthesizer about to make the chip's sample [tick], counted from
    T-state 0, whose registers hold [registers] (512 bytes, copied). The
    envelope's step pattern, both LFOs and the noise run on the sample
    index, so a note written from then on makes the same samples as in a
    synthesizer started earlier.

    What came before [tick] is not known. Every envelope is at its
    quietest and in release. A channel whose key-on bit is already set
    counts as held, so it sounds only after a key-off and a new key-on. An
    operator counts its phase from [tick] until its next key-on; rhythm
    mode's hi-hat, snare and cymbal read the phases of the hi-hat's and
    the cymbal's operators, so those three match an earlier start only
    once both operators have been keyed. Raises [Invalid_argument] for a
    negative [tick] or [registers] of another length. *)

val write : t -> int -> int -> unit
(** [write t r v]: register [r] (000h-1FFh) takes the low 8 bits of [v]
    from the next {!sample} on; any other [r] is dropped. A key-on bit
    that rises starts the attack and puts the operator's phase at 0; one
    that falls starts the release. Which register a port write reaches
    (outside OPL3 mode the second bank's writes land in the first) is
    the caller's business ({!Moonsound}). *)

val register : t -> int -> int
(** The value register [r] (taken modulo 512) last took. *)

val sample : t -> unit
(** Makes the next sample and moves every phase, envelope and LFO on by
    one sample. *)

val output : t -> int * int
(** The last sample, outputs A and B: the sum of the channels each sends
    there, held to the 16-bit range. One channel at full volume swings
    about +-4084; ymfm's YMF262 counts twice that. (0, 0) before the first
    {!sample}. *)

val clipped : t -> int
(** How many outputs went past the 16-bit range and were held at its
    edge. *)
