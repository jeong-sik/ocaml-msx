(* Box averages of the PSG and YM2413 levels on the T-state grid. See
   msx_audio.mli. *)

let clock_hz = 3579545
let opll_cycles = 72

let sample_max = 32767
let sample_min = -32768

type t = {
  rate : int;
  first_index : int;  (** the first sample [take] returns *)
  mutable index : int;  (** the sample being filled *)
  mutable first : int;  (** its first T-state *)
  mutable stop : int;  (** the T-state after its last *)
  mutable sum : int;  (** level × T-states over [first, at) *)
  mutable at : int;  (** the first T-state not mixed *)
  out : Buffer.t;
  mutable clipped : int;
  psg : Psg.t;
  mutable psg_next : int;  (** T-state of the next PSG tick *)
  opll : Ym2413.t;
  mutable opll_next : int;  (** T-state where the next YM2413 sample starts *)
  mutable fm : int;  (** the YM2413 sample being held, outputs summed *)
}

(* [j * clock_hz / rate] without forming the product, which passes 2^62
   after some 300 days of machine time at 49716 Hz. *)
let boundary rate j = ((j / rate) * clock_hz) + ((j mod rate) * clock_hz / rate)

(* The sample whose T-states hold [c]: the last j with [boundary j <= c].
   [c * rate / clock_hz], split the same way, is at most one short. *)
let index_at rate c =
  let j = ((c / clock_hz) * rate) + ((c mod clock_hz) * rate / clock_hz) in
  if boundary rate (j + 1) <= c then j + 1 else j

let fm_level o =
  let s = ref 0 in
  for i = 0 to Ym2413.outputs - 1 do
    s := !s + Ym2413.output o i
  done;
  !s

let create ~rate ~now ~psg ~opll =
  if rate <= 0 || rate > clock_hz then invalid_arg "Msx_audio.create: need 0 < rate <= 3579545";
  if now < 0 then invalid_arg "Msx_audio.create: negative T-state";
  let index = index_at rate now in
  let first = boundary rate index in
  let tick = now / Psg.tick_cycles and sample = now / opll_cycles in
  let chip = Ym2413.resume ~sample ~registers:opll in
  Ym2413.step chip;
  { rate;
    first_index = (if first = now then index else index + 1);
    index;
    first;
    stop = boundary rate (index + 1);
    sum = 0;
    at = now;
    out = Buffer.create 4096;
    clipped = 0;
    psg = Psg.create ~tick psg;
    psg_next = (tick + 1) * Psg.tick_cycles;
    opll = chip;
    opll_next = (sample + 1) * opll_cycles;
    fm = fm_level chip }

let position t = t.at
let clipped t = t.clipped

let next_sample t =
  max t.first_index (t.index - (Buffer.length t.out / 2))

let take t =
  let b = Buffer.to_bytes t.out in
  Buffer.clear t.out;
  b

(* Rounds half away from zero, so a level and its negation round alike. *)
let div_round a b = if a >= 0 then (a + (b / 2)) / b else -((-a + (b / 2)) / b)

let finish t =
  if t.index >= t.first_index then begin
    let v = div_round t.sum (t.stop - t.first) in
    let v =
      if v > sample_max then (t.clipped <- t.clipped + 1; sample_max)
      else if v < sample_min then (t.clipped <- t.clipped + 1; sample_min)
      else v
    in
    Buffer.add_int16_le t.out v
  end;
  t.index <- t.index + 1;
  t.first <- t.stop;
  t.stop <- boundary t.rate (t.index + 1);
  t.sum <- 0

let render t ~until =
  while t.at < until do
    let e = min (min t.psg_next t.opll_next) (min t.stop until) in
    t.sum <- t.sum + ((Psg.level t.psg + t.fm) * (e - t.at));
    t.at <- e;
    if e = t.stop then finish t;
    if e = t.psg_next then begin
      Psg.tick t.psg;
      t.psg_next <- e + Psg.tick_cycles
    end;
    if e = t.opll_next then begin
      Ym2413.step t.opll;
      t.fm <- fm_level t.opll;
      t.opll_next <- e + opll_cycles
    end
  done

let catch_up t ~at name =
  if at < t.at then invalid_arg (name ^ ": T-state before the mixed position");
  render t ~until:at

let psg_write t ~at r v =
  catch_up t ~at "Msx_audio.psg_write";
  Psg.write t.psg r v

let opll_write t ~at r v =
  catch_up t ~at "Msx_audio.opll_write";
  Ym2413.write_register t.opll r v

(* The canonical RIFF WAVE layout: a "fmt " chunk of 16 bytes for PCM
   (format 1), then the "data" chunk. *)
let wav_header_bytes = 44
let riff_size_after_id = 36
let fmt_chunk_bytes = 16
let pcm_format = 1
let mono = 1
let bits_per_sample = 16
let bytes_per_sample = bits_per_sample / 8

(* The RIFF size fields are unsigned 32-bit. *)
let riff_max = 0xffff_ffff

let wav_header ~rate ~data_bytes =
  if rate <= 0 || rate > clock_hz then invalid_arg "Msx_audio.wav_header: need 0 < rate <= 3579545";
  if data_bytes < 0 || data_bytes > riff_max - riff_size_after_id then
    invalid_arg "Msx_audio.wav_header: data_bytes outside what a WAV file holds";
  let b = Bytes.create wav_header_bytes in
  Bytes.blit_string "RIFF" 0 b 0 4;
  Bytes.set_int32_le b 4 (Int32.of_int (riff_size_after_id + data_bytes));
  Bytes.blit_string "WAVEfmt " 0 b 8 8;
  Bytes.set_int32_le b 16 (Int32.of_int fmt_chunk_bytes);
  Bytes.set_int16_le b 20 pcm_format;
  Bytes.set_int16_le b 22 mono;
  Bytes.set_int32_le b 24 (Int32.of_int rate);
  Bytes.set_int32_le b 28 (Int32.of_int (rate * mono * bytes_per_sample));
  Bytes.set_int16_le b 32 (mono * bytes_per_sample);
  Bytes.set_int16_le b 34 bits_per_sample;
  Bytes.blit_string "data" 0 b 36 4;
  Bytes.set_int32_le b 40 (Int32.of_int data_bytes);
  b
