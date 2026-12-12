(** The sound of the Moonsound's YMF278B wave part: 24 slots, each playing
    an 8-, 12- or 16-bit sample from the chip's memory at 44100 samples a
    second (33.8688 MHz / 768). The formats, rates, decay levels, LFO
    speeds and the vibrato, tremolo and pan depths are the YMF278B
    datasheet's. The step size, the attack's shape, the TL steps and the
    pseudo-reverb rate are Valley Bell's recordings of the chip, the
    damping rates openMSX's reading of the manual's times and the 3 dB
    pan step's 3/4 openMSX's guess, all as openMSX 21.0's YMF278.cc
    describes them (GPL, read for behaviour only). The behaviour follows
    openMSX's except where noted; the output has not been compared with
    an openMSX run.

    - Pitch: [2 ^ (octave - 1) x (1024 + F-number) / 1024] samples a
      sample, the octave a signed 4-bit -7..7 (-8 stops the sample),
      read between two samples linearly. Past the header's end the
      position jumps back by the loop's length.
    - Envelope in steps of 0.09375 dB, silent from -60 dB: an attack that
      closes 1/16 of the distance to 0 dB a step, decays to the decay level
      (3 dB a step; 15 is 93 dB) and on, and a release, at the OPL rates
      ({!Opl_tables.rate_steps}) of 4 x the register plus the rate
      correction. Key-on restarts the sample; AR 15 starts at 0 dB. The
      first decay ends at or past the decay level on a sample its rate
      may move on (every 4096th for D1R 0), so a decay level written
      lower takes effect there. Damping takes every fall at rate 48 to -12 dB, then 63; else
      the pseudo-reverb bit sets every fall from -18 dB to rate 20, the
      rate correction ignored.
    - TL (0.375 dB) is applied after the envelope and also silent from -60
      dB. A new TL is reached one step every 27 samples going down, every
      13.5 going up, unless written with bit 0 set.
    - An LFO per slot (0.168 to 7.066 Hz) for vibrato (up to 79 cents) and
      tremolo (up to 11.9 dB), stopped and reset while 68h-7Fh bit 5 is
      set.
    - Pan in 3 dB steps (one taken as 3/4, two as 1/2), and silence for a
      slot whose 68h-7Fh bit 4 sends it to the output pins the Moonsound
      leaves unconnected.

    Each sample moves the envelope counter, the TL steps and the LFOs on
    by one, also while every slot is off (openMSX holds them then). *)

type t

val create : index:int -> Ymf278.t -> t
(** A synthesizer about to make the chip's sample [index], counted from
    T-state 0, for a chip whose state is [chip] (kept, not copied: give it
    a {!Ymf278.copy}). The envelope counter runs on the sample index, so
    a note keyed from then on makes the same samples as in a synthesizer
    started earlier. Every slot starts off, its LFO at 0 and its TL at its
    register: a key held on sounds only after it goes off and on again or
    its wave is loaded again. *)

val write : t -> int -> int -> unit
(** The chip's register write ({!Ymf278.write}) and what it starts: a
    wave load restarts a keyed slot, a key-on or key-off, a TL written
    with bit 0, an LFO reset. *)

val read : t -> int -> unit
(** The chip's register read, for the memory address it moves. *)

val register : t -> int -> int
(** The chip's register as last written. *)

val sample : t -> unit
(** Makes the next sample, then moves every position, envelope, TL and
    LFO on by one sample. *)

val output : t -> int * int
(** The last sample's left and right: each slot's 16-bit sample after
    envelope, TL and pan, summed. (0, 0) before the first {!sample}. *)

val index : t -> int
(** The sample {!sample} makes next. *)
