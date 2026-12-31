(* The YMF278B wave part's sound, written from the behaviour list in
   ymf278_synth.mli. Where its facts come from:
   - the YMF278B datasheet: the sample formats, the rates and rate
     correction, the decay levels, the LFO speeds, the vibrato and tremolo
     depths, pan;
   - Valley Bell's recordings of the chip, as openMSX 21.0
     src/sound/YMF278.cc reports them: the 0.09375 dB steps and silence
     from -60 dB, the attack's shape, the TL steps, the pseudo-reverb
     rate;
   - openMSX's own reading of the manual: the damping rates (from its
     table of times) and a 3 dB pan step taken as 3/4;
   - the OPL envelope timing that {!Opl_tables} shares with the other FM
     chips.
   openMSX is GPL: it was read for those behaviours and checked against,
   no code is taken from it. *)

module Chip = Ymf278

let slots = Chip.slots

(* --- The slots' registers: 24 of each, from these *)

let wave_low = 0x08
let fnum_low = 0x20
let octave_fnum_high = 0x38
let level_reg = 0x50
let control_reg = 0x68
let lfo_vib_reg = 0x80
let ar_d1r_reg = 0x98
let dl_d2r_reg = 0xB0
let rc_rr_reg = 0xC8
let am_reg = 0xE0
let field chip base s = Chip.register chip (base + s)
let high_nibble v = v lsr 4
let low_nibble v = v land 0x0F

let key_bit = 0x80
let damp_bit = 0x40
let lfo_reset_bit = 0x20
let pin_bit = 0x10  (* the slot's output pin; the Moonsound's other pins are unconnected *)
let reverb_bit = 0x08
let level_direct_bit = 0x01
let depth_bits = 0x07
let lfo_speed_shift = 3

let octave chip s =
  let o = high_nibble (field chip octave_fnum_high s) in
  if o land 0x08 <> 0 then o - 16 else o

let fnum chip s = ((field chip octave_fnum_high s land 0x07) lsl 7) lor (field chip fnum_low s lsr 1)
let lfo_running chip s = field chip control_reg s land lfo_reset_bit = 0

(* --- Levels *)

(* Attenuation counts steps of 0.09375 dB. 64 steps halve the level, and
   between halvings it falls on a straight line, 128/128 down to 65/128 of
   the halving above. From 640 steps (-60 dB) on, silence. Gains are in
   1/32768. *)
let steps_per_halving = 64
let silent = 640
let gain_bits = 15

let gain =
  Array.init silent (fun e ->
      let line = (2 * steps_per_halving) - (e mod steps_per_halving) in
      (line lsl 8) lsr (e / steps_per_halving))

let attenuate x e = if e >= silent then 0 else (x * gain.(e)) asr gain_bits

(* TL counts 0.375 dB, four steps. TL 7Fh is off: a level past silence
   (FFh) that the TL steps walk toward like any other. *)
let steps_per_tl = 4
let tl_register_off = 0x7F
let tl_off = 0xFF

let tl_target chip s =
  let v = field chip level_reg s lsr 1 in
  if v = tl_register_off then tl_off else v

(* The TL moves one step toward its register: quieter on every 27th
   sample, louder on the other multiples of 9 (13.5 samples apart on
   average). *)
let quieter_every = 27
let louder_every = 9

let glide ~counter tl target =
  if counter mod quieter_every = 0 then if tl < target then tl + 1 else tl
  else if counter mod louder_every = 0 && tl > target then tl - 1
  else tl

(* --- Envelope *)

type phase = Attack | First_decay | Second_decay | Release | Done

(* The decay level: DL n ends the first decay at 3n dB, 32 steps each;
   DL 15 at 93 dB, past silence. *)
let steps_per_3db = 32
let dl_top = 15
let dl_top_3db = 31

let decay_level chip s =
  let d = high_nibble (field chip dl_d2r_reg s) in
  steps_per_3db * if d = dl_top then dl_top_3db else d

(* Internal rates 0-63. A register value of 1-14 gives four times itself
   plus the rate correction: twice (octave + RC, held to 0-15), plus
   F-number bit 9; none when RC is 15. 0 never moves, 15 is the top. *)
let rate_top = 63
let register_top = 15
let rc_off = 15
let correction_top = 15

let internal_rate chip s v =
  if v = 0 then 0
  else if v = register_top then rate_top
  else
    let rc = high_nibble (field chip rc_rr_reg s) in
    let correction =
      if rc = rc_off then 0
      else (2 * Int.max 0 (Int.min correction_top (octave chip s + rc))) + ((fnum chip s lsr 9) land 1)
    in
    Int.min rate_top ((4 * v) + correction)

(* Damping (control bit 6) takes every fall at rate 48 to -12 dB, then at
   63. Without it the pseudo-reverb bit takes every fall from -18 dB at
   rate 20, the rate correction ignored. *)
let damp_slow_rate = 48
let damp_slow_until = 4 * steps_per_3db
let reverb_rate = 20
let reverb_from = 6 * steps_per_3db

let fall_rate chip s level v =
  if field chip control_reg s land damp_bit <> 0 then if level < damp_slow_until then damp_slow_rate else rate_top
  else if field chip octave_fnum_high s land reverb_bit <> 0 && level >= reverb_from then reverb_rate
  else internal_rate chip s v

let attack_rate chip s = internal_rate chip s (high_nibble (field chip ar_d1r_reg s))

let rate chip s phase level =
  match phase with
  | Attack -> attack_rate chip s
  | First_decay -> fall_rate chip s level (low_nibble (field chip ar_d1r_reg s))
  | Second_decay -> fall_rate chip s level (low_nibble (field chip dl_d2r_reg s))
  | Release -> fall_rate chip s level (low_nibble (field chip rc_rr_reg s))
  | Done -> 0

(* Rate r may move on samples that are multiples of 2^(12 - r/4), on
   every sample from 48 on; Opl_tables.rate_steps says by how much. Rate
   0 gets a chance every 4096 samples and never moves. *)
let every_sample_quarter = 12

let moves ~rate ~counter =
  let shift = Int.max 0 (every_sample_quarter - (rate / 4)) in
  counter land ((1 lsl shift) - 1) = 0

(* The attack closes 1/16 of the distance to one step past 0 dB a move
   for each step a fall would take, rounded up. *)
let attack_fraction = 16

let after_attack chip s = if decay_level chip s <> 0 then First_decay else Second_decay

(* --- LFO: an 18-bit phase per slot *)

let lfo_bits = 18
let lfo_mask = (1 lsl lfo_bits) - 1
let sample_rate = 44100.

(* Speeds 0-7 run at the datasheet's 0.168 .. 7.066 Hz. *)
let lfo_steps =
  Array.map
    (fun hz -> int_of_float (Float.round (float_of_int (1 lsl lfo_bits) *. hz /. sample_rate)))
    [| 0.168; 2.019; 3.196; 4.206; 5.215; 5.888; 6.224; 7.066 |]

(* Vibrato depths 0-7, the datasheet's cents as F-number steps, [1024 x
   (2 ^ (cents / 1200) - 1)]: 0 to 48. *)
let fnum_one = 1024

let vibrato_depths =
  Array.map
    (fun cents -> int_of_float (Float.round (float_of_int fnum_one *. (Float.pow 2. (cents /. 1200.) -. 1.))))
    [| 0.; 3.378; 5.065; 6.750; 10.114; 20.170; 40.106; 79.307 |]

(* The vibrato is a triangle of 64 steps a period: from 0 up to 15, back
   to 0, down to -15 and back, times the depth over 12. *)
let vibrato_quarter = 16
let vibrato_peak = vibrato_quarter - 1
let vibrato_divisor = 12

let vibrato_shape phase =
  let v = phase lsr (lfo_bits - 6) in
  let q = v mod vibrato_quarter in
  match v / vibrato_quarter with 0 -> q | 1 -> vibrato_peak - q | 2 -> -q | _ -> q - vibrato_peak

let vibrato phase depth = vibrato_shape phase * vibrato_depths.(depth) / vibrato_divisor

(* Tremolo depths 0-7, the datasheet's dB as [dB / 6 x 64 + 1] (0 for 0
   dB): the steps the tremolo adds at its deepest, in 1/128 of a
   triangle 0..127..0 that takes 256 steps a period. *)
let tremolo_depths =
  Array.map
    (fun db -> if db = 0. then 0 else int_of_float (Float.round (db /. 6. *. float_of_int steps_per_halving)) + 1)
    [| 0.; 1.781; 2.906; 3.656; 4.406; 5.906; 7.406; 11.910 |]

let tremolo_half = 128
let tremolo_bits = 7

let tremolo phase depth =
  let a = phase lsr (lfo_bits - 8) in
  let tri = if a < tremolo_half then a else (2 * tremolo_half) - 1 - a in
  (tri * tremolo_depths.(depth)) lsr tremolo_bits

(* --- Pan: 0 centre, 1-6 the left down 3 dB a step, 7 the left off, 8
   both off, 9 the right off, 10-15 the right down 6 to 1 steps. One step
   of 3 dB is taken as 3/4, two as a half. Gains in 1/32. *)
let pan_bits = 5
let pan_one = 1 lsl pan_bits

let pan_gain = function
  | None -> 0
  | Some n -> if n land 1 = 0 then pan_one asr (n / 2) else (pan_one * 3 / 4) asr (n / 2)

let pan_gains =
  Array.init 16 (fun p ->
      let left = if p <= 6 then Some p else if p <= 8 then None else Some 0 in
      let right = if p <= 7 then Some 0 else if p <= 9 then None else Some (16 - p) in
      (pan_gain left, pan_gain right))

(* --- The sample: its format, where it lies, its end and loop *)

type format = Pcm8 | Pcm12 | Pcm16 | Reserved

type wave = {
  format : format;
  base : int;  (* its first byte *)
  length : int;  (* samples before the end, 1 to 65536 *)
  loop_back : int;  (* how far the position jumps back past the end *)
}

let samples = 0x10000
let sample_mask = samples - 1

(* The header gives the end as 65536 minus the length, and the loop as
   the sample the end jumps back to. *)
let wave_of chip s =
  let length = samples - Chip.sample_end chip s in
  { format = (match Chip.sample_bits chip s with 0 -> Pcm8 | 1 -> Pcm12 | 2 -> Pcm16 | _ -> Reserved);
    base = Chip.sample_start chip s; length; loop_back = length - Chip.sample_loop chip s }

(* A position past the end jumps back by the loop's length from wherever
   it got to, so a step longer than the loop overshoots it. Positions are
   16 bits. *)
let wrap w p =
  let p = p land sample_mask in
  if p >= w.length then (p - w.loop_back) land sample_mask else p

let sign_extend ~bits v =
  let top = 1 lsl (bits - 1) in
  (v lxor top) - top

(* Sample [n] as a signed 16-bit value. 12-bit samples come in pairs of 3
   bytes: the first byte and the middle byte's low nibble, then the last
   byte and the middle byte's high nibble. *)
let byte chip w i = Chip.memory chip (w.base + i)

let decode chip w n =
  match w.format with
  | Pcm8 -> sign_extend ~bits:8 (byte chip w n) lsl 8
  | Pcm12 ->
    let at = 3 * (n lsr 1) in
    let v =
      if n land 1 = 0 then (byte chip w at lsl 4) lor low_nibble (byte chip w (at + 1))
      else (byte chip w (at + 2) lsl 4) lor high_nibble (byte chip w (at + 1))
    in
    sign_extend ~bits:12 v lsl 4
  | Pcm16 -> sign_extend ~bits:16 ((byte chip w (2 * n) lsl 8) lor byte chip w ((2 * n) + 1))
  | Reserved -> 0

(* The cursor: the position in its top 16 bits, the fraction to the next
   sample in its low 16. A step is [(1024 + F-number) x 2 ^ (octave + 5)]
   fractions, [2 ^ (octave - 1) x (1 + F/1024)] samples; octave -8 holds
   the sample. *)
let fraction_bits = 16
let fraction_mask = (1 lsl fraction_bits) - 1
let octave_held = -8
let octave_top = 7
let step_at_top = 12

let step ~octave f = if octave = octave_held then 0 else (f lsl step_at_top) asr (octave_top - octave)

let advance_cursor w cursor step =
  let ahead = (cursor land fraction_mask) + step in
  let whole = ahead lsr fraction_bits in
  let p = cursor lsr fraction_bits in
  let p = if whole = 0 then p else wrap w (p + whole) in
  (p lsl fraction_bits) lor (ahead land fraction_mask)

(* --- The slots *)

type slot = {
  mutable wave : wave;
  mutable cursor : int;
  mutable phase : phase;
  mutable level : int;  (* the envelope's attenuation in steps *)
  mutable tl : int;  (* 0-FFh, on its way to the register's *)
  mutable held : bool;  (* the key *)
  mutable lfo : int;
}

type t = {
  chip : Chip.t;
  slot : slot array;
  mutable index : int;
  mutable left : int;
  mutable right : int;
}

(* A key-on starts the sample over, and the envelope from silence; an
   attack at the top rate is at 0 dB at once. *)
let start_note chip s sl =
  sl.cursor <- 0;
  if attack_rate chip s >= rate_top then begin
    sl.level <- 0;
    sl.phase <- after_attack chip s
  end
  else begin
    sl.level <- silent;
    sl.phase <- Attack
  end

let create ~index chip =
  { chip; index; left = 0; right = 0;
    slot =
      Array.init slots (fun s ->
          { wave = wave_of chip s; cursor = 0; phase = Done; level = silent; tl = tl_target chip s;
            held = field chip control_reg s land key_bit <> 0; lfo = 0 }) }

let register t r = Chip.register t.chip r
let index t = t.index
let output t = (t.left, t.right)
let read t r = ignore (Chip.read t.chip r)

type touched = Wave_number of int | Total_level of int | Control of int | Elsewhere

let touched r =
  let within base = r >= base && r < base + slots in
  if within wave_low then Wave_number (r - wave_low)
  else if within level_reg then Total_level (r - level_reg)
  else if within control_reg then Control (r - control_reg)
  else Elsewhere

let write t r v =
  Chip.write t.chip r v;
  let chip = t.chip in
  match touched (r land (Chip.registers - 1)) with
  | Wave_number s ->
    let sl = t.slot.(s) in
    sl.wave <- wave_of chip s;
    if sl.held then start_note chip s sl else sl.cursor <- 0
  | Total_level s -> if v land level_direct_bit <> 0 then t.slot.(s).tl <- tl_target chip s
  | Control s ->
    let sl = t.slot.(s) in
    if v land lfo_reset_bit <> 0 then sl.lfo <- 0;
    let on = v land key_bit <> 0 in
    if on <> sl.held then begin
      sl.held <- on;
      if on then start_note chip s sl else sl.phase <- Release
    end
  | Elsewhere -> ()

(* The slot's sample now, after envelope, tremolo and TL, into the two
   outputs; then its cursor one sample on, vibrato bending the step. *)
let play t s sl =
  let chip = t.chip and w = sl.wave in
  let p = sl.cursor lsr fraction_bits and frac = sl.cursor land fraction_mask in
  let a = decode chip w p and b = decode chip w (wrap w (p + 1)) in
  let x = a + (((b - a) * frac) asr fraction_bits) in
  let lfo = lfo_running chip s in
  let am = field chip am_reg s land depth_bits in
  let swell = if lfo && am <> 0 then tremolo sl.lfo am else 0 in
  let v = attenuate (attenuate x (sl.level + swell)) (sl.tl * steps_per_tl) in
  let c = field chip control_reg s in
  if c land pin_bit = 0 then begin
    let gl, gr = pan_gains.(low_nibble c) in
    t.left <- t.left + ((v * gl) asr pan_bits);
    t.right <- t.right + ((v * gr) asr pan_bits)
  end;
  let vib = field chip lfo_vib_reg s land depth_bits in
  let bend = if lfo && vib <> 0 then vibrato sl.lfo vib else 0 in
  sl.cursor <- advance_cursor w sl.cursor (step ~octave:(octave chip s) (fnum_one + fnum chip s + bend))

(* What moves on sample [counter] of the envelope counter: the TL, the
   LFO and the envelope. The phase changes only when the envelope may
   move. *)
let tick t s sl ~counter =
  let chip = t.chip in
  sl.tl <- glide ~counter sl.tl (tl_target chip s);
  if lfo_running chip s then
    sl.lfo <- (sl.lfo + lfo_steps.((field chip lfo_vib_reg s lsr lfo_speed_shift) land depth_bits)) land lfo_mask;
  let rate = rate chip s sl.phase sl.level in
  let frozen = sl.phase = Done || (sl.phase = Attack && rate >= rate_top) in
  if (not frozen) && moves ~rate ~counter then begin
    let n = Opl_tables.rate_steps ~rate ~counter in
    match sl.phase with
    | Attack ->
      let level = sl.level - ((((sl.level + 1) * n) + attack_fraction - 1) / attack_fraction) in
      if level <= 0 then begin
        sl.level <- 0;
        sl.phase <- after_attack chip s
      end
      else sl.level <- level
    | First_decay ->
      sl.level <- sl.level + n;
      if sl.level >= decay_level chip s then sl.phase <- (if sl.level < silent then Second_decay else Done)
    | Second_decay | Release ->
      if sl.level + n >= silent then begin
        sl.level <- silent;
        sl.phase <- Done
      end
      else sl.level <- sl.level + n
    | Done -> ()
  end

let sample t =
  t.left <- 0;
  t.right <- 0;
  t.index <- t.index + 1;
  for s = 0 to slots - 1 do
    let sl = t.slot.(s) in
    if sl.phase <> Done then play t s sl;
    tick t s sl ~counter:t.index
  done
