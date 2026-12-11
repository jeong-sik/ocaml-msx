(* The MSX PSG as a sound source. psg.mli gives the sources for the timing,
   the volume table and the noise register. *)

let tick_cycles = 16
let channels = 3
let full_level = 4096

(* round (4096 * 10 ** (-1.5 * (31 - l) / 20)), l = 1-31; entry 0 is
   silence. psg_test recomputes it. *)
let levels =
  [| 0; 23; 27; 33; 39; 46; 55; 65; 77; 92; 109; 130; 154; 183; 217; 258; 307; 365; 434;
     516; 613; 728; 866; 1029; 1223; 1453; 1727; 2053; 2440; 2900; 3446; 4096 |]

let max_volume = Array.length levels - 1

let volume_level l = levels.(l)

(* Registers the synthesizer reads: R#0-R#13. *)
let registers = 14
let r_noise_period = 6
let r_mixer = 7
let r_volume = 8
let r_envelope_low = 11
let r_envelope_high = 12
let r_shape = 13

let volume_envelope_bit = 0x10
let volume_mask = 0x0f
let tone_high_mask = 0x0f
let noise_period_mask = 0x1f
let shape_mask = 0x0f

(* R#13 bits. *)
let shape_cont = 8
let shape_att = 4
let shape_alt = 2
let shape_hold = 1

let envelope_steps = max_volume + 1

(* The noise register shifts every 2 NP ticks. *)
let noise_prescale = 2
let noise_bits = 17
let noise_seed = 1
let noise_step s = (s lsr 1) lor (((s lxor (s lsr 3)) land 1) lsl (noise_bits - 1))

type t = {
  regs : int array;
  tone_period : int array;
  tone_count : int array;
  tone_out : int array;  (** 0 low, 1 high *)
  mutable noise_period : int;  (** ticks per shift: 2 NP *)
  mutable noise_count : int;
  mutable noise : int;
  mutable envelope_period : int;
  mutable envelope_count : int;
  mutable envelope_step : int;  (** steps since R#13 was written *)
  channel : int array;  (** each channel's level now *)
  mutable level : int;
}

let envelope_level ~shape p =
  let ramp = p / envelope_steps and i = p mod envelope_steps in
  let along rising = if rising then i else max_volume - i in
  let att = shape land shape_att <> 0 and alt = shape land shape_alt <> 0 in
  if ramp = 0 then along att
  else if shape land shape_cont = 0 then 0
  else if shape land shape_hold <> 0 then (if att <> alt then max_volume else 0)
  else if alt then along (att <> (ramp land 1 = 1))
  else along att

let tone_period_of regs c =
  max 1 (regs.(2 * c) lor ((regs.((2 * c) + 1) land tone_high_mask) lsl 8))

let noise_period_of regs = noise_prescale * max 1 (regs.(r_noise_period) land noise_period_mask)

let envelope_period_of regs = max 1 (regs.(r_envelope_low) lor (regs.(r_envelope_high) lsl 8))

(* A fixed volume v is table entry 2v + 1; 0 is silence. *)
let fixed_volume v = if v = 0 then 0 else (2 * v) + 1

let refresh t =
  let mixer = t.regs.(r_mixer) in
  let envelope = envelope_level ~shape:(t.regs.(r_shape) land shape_mask) t.envelope_step in
  let noise_high = t.noise land 1 = 1 in
  let sum = ref 0 in
  for c = 0 to channels - 1 do
    let tone_off = mixer land (1 lsl c) <> 0 and noise_off = mixer land (8 lsl c) <> 0 in
    let high = (tone_off || t.tone_out.(c) = 1) && (noise_off || noise_high) in
    let v = t.regs.(r_volume + c) in
    let volume = if v land volume_envelope_bit <> 0 then envelope else fixed_volume (v land volume_mask) in
    let l = if high then levels.(volume) else 0 in
    t.channel.(c) <- l;
    sum := !sum + l
  done;
  t.level <- !sum

let create ~tick regs =
  if Array.length regs < registers then invalid_arg "Psg.create: fewer than 14 registers";
  if tick < 0 then invalid_arg "Psg.create: negative tick";
  let regs = Array.init registers (fun r -> regs.(r) land 0xff) in
  let tone_period = Array.init channels (tone_period_of regs) in
  let noise_period = noise_period_of regs and envelope_period = envelope_period_of regs in
  let t =
    { regs;
      tone_period;
      tone_count = Array.map (fun p -> tick mod p) tone_period;
      tone_out = Array.map (fun p -> (tick / p) land 1) tone_period;
      noise_period;
      noise_count = tick mod noise_period;
      noise = Lfsr.advance ~bits:noise_bits ~step:noise_step noise_seed (tick / noise_period);
      envelope_period;
      envelope_count = tick mod envelope_period;
      envelope_step = tick / envelope_period;
      channel = Array.make channels 0;
      level = 0 }
  in
  refresh t;
  t

let write t r v =
  if r >= 0 && r < registers then begin
    t.regs.(r) <- v land 0xff;
    (match r with
     | 0 | 1 | 2 | 3 | 4 | 5 -> t.tone_period.(r / 2) <- tone_period_of t.regs (r / 2)
     | 6 -> t.noise_period <- noise_period_of t.regs
     | 11 | 12 -> t.envelope_period <- envelope_period_of t.regs
     | 13 ->
       t.envelope_count <- 0;
       t.envelope_step <- 0
     | _ -> ());
    refresh t
  end

let tick t =
  for c = 0 to channels - 1 do
    let n = t.tone_count.(c) + 1 in
    if n >= t.tone_period.(c) then begin
      t.tone_count.(c) <- 0;
      t.tone_out.(c) <- 1 - t.tone_out.(c)
    end
    else t.tone_count.(c) <- n
  done;
  let n = t.noise_count + 1 in
  if n >= t.noise_period then begin
    t.noise_count <- 0;
    t.noise <- noise_step t.noise
  end
  else t.noise_count <- n;
  let n = t.envelope_count + 1 in
  if n >= t.envelope_period then begin
    t.envelope_count <- 0;
    t.envelope_step <- t.envelope_step + 1
  end
  else t.envelope_count <- n;
  refresh t

let level t = t.level
let channel_level t c = t.channel.(c)
