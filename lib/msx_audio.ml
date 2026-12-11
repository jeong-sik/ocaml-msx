(* Box averages of the PSG, the key click and the YM2413 levels on the
   T-state grid. See msx_audio.mli for the grids and msx.mli for where the
   weights come from. *)

let clock_hz = 3579545
let opll_cycles = 72

let sample_max = 32767
let sample_min = -32768

(* The mix is summed in 1/[scale] of a PSG level unit so that every weight
   is a whole number: the key click's 65024/21 asks for 21, the FM-PAC's
   13/9 of MSX-MUSIC for 9, the Moonsound's mix levels and its two
   outputs' mean for 32; 63 x 32 holds them all. Scaling every weight by
   one factor leaves every rounded sample as it was. The PSG and
   MSX-MUSIC's YM2413 weigh 1, as they did before the click came. The
   weights below were worked out at 63 and are kept so, times [wide]. *)
let wide = 32
let scale = 63 * wide
let psg_weight = scale
let music_weight = scale

(* The FM-PAC's YM2413 at 13/9 of MSX-MUSIC's: openMSX 21.0 gives the
   FM-PAC volume 13000 (share/extensions/fmpac.xml) and MSX-MUSIC 9000
   (share/machines/C-BIOS_MSX2+.xml), both the same YM2413 core. *)
let fmpac_weight = 91 * wide

(* The Y8950 at 12/21 of a PSG level unit per Opl unit. openMSX 21.0
   gives MSX-AUDIO volume 12000 (share/extensions/audio.xml) against the
   PSG's 21000, and scales a Y8950 channel at full volume (dB2LinTab's
   2047) by 1/2048 (Y8950.cc DB2LIN_AMP_BITS) to one unit, as it does a
   PSG channel at volume 15 (AY8910.cc). Here a PSG channel at volume 15
   is 4096 and a full Opl channel 4084, taken as 4096: 63 x 12 / 21. *)
let y8950_weight = 36 * wide

(* The ADPCM unit's output in Opl units. openMSX 21.0 adds its sample
   (Y8950Adpcm::calcSample, a full-scale level at envelope 255 about 2040)
   to the Y8950's channels unscaled, where a full melody channel is 2047
   (Y8950::generateChannels); a full Opl channel is twice that. *)
let adpcm_to_opl = 2

(* The key click while PPI port C bit 7 is high: 65024/21 PSG units, about
   0.756 of one PSG channel at volume 15. openMSX 21.0 gives the click a
   1-bit DAC stepping from 0x80 to 0xFF, 127/128 of the DAC's range
   (KeyClick.cc, DACSound8U.cc), at volume 16000 against the PSG's 21000
   (share/machines/C-BIOS_MSX2+.xml), and a PSG channel at volume 15 one
   unit (AY8910.cc): 127/128 x 16000/21000 x 4096 = 65024/21 = 195072/63. *)
let click_high = 195072 * wide

(* The Moonsound's FM part per unit of each of its outputs A and B.
   openMSX 21.0 gives the Moonsound volume 17000
   (share/extensions/moonsound.xml) against the PSG's 21000, and scales
   its YMF262 by 1/4096 (YMF262::getAmplificationFactorImpl), where a
   channel at full volume is about 4084, as one is here; the YMF278B's
   mix level starts at -9 dB, 6/16, on both sides (YMF262::reset,
   setMixLevel 0x1B). The mono mix is the outputs' mean:
   63 x 32 x 17/21 x 6/16 / 2 = 306. *)
let moonsound_fm_weight = 306

(* The YMF278B's OPL3 makes a sample every 684 clocks of 33.8688 MHz:
   13602271/188160 T-states (about 72.29). Sample [k] holds from the
   first T-state at or after its start. *)
let opl3_num = 13602271
let opl3_den = 188160

let opl3_boundary k = ((k / opl3_den) * opl3_num) + ((((k mod opl3_den) * opl3_num) + opl3_den - 1) / opl3_den)

(* The sample holding T-state [c]: the last k with [opl3_boundary k <= c]. *)
let opl3_index_at c = ((c / opl3_num) * opl3_den) + ((c mod opl3_num) * opl3_den / opl3_num)

type t = {
  rate : int;
  first_index : int;  (** the first sample [take] returns *)
  mutable index : int;  (** the sample being filled *)
  mutable first : int;  (** its first T-state *)
  mutable stop : int;  (** the T-state after its last *)
  mutable sum : int;  (** level x T-states over [first, at), in 1/scale units *)
  mutable at : int;  (** the first T-state not mixed *)
  out : Buffer.t;
  mutable clipped : int;
  psg : Psg.t;
  mutable psg_next : int;  (** T-state of the next PSG tick *)
  mutable click : int;  (** the key click's level now, in 1/scale units *)
  music : Ym2413.t option;  (** MSX-MUSIC's YM2413, when the machine has one *)
  mutable fmpac : Ym2413.t option;  (** an FM-PAC cartridge's YM2413 *)
  mutable music_next : int;
      (** T-state where the FM chips' next sample starts (the YM2413s' and
          the Y8950's, all on the 72 T-state grid); [max_int] without any *)
  mutable music_level : int;  (** MSX-MUSIC's sample being held, outputs summed *)
  mutable fmpac_level : int;  (** the FM-PAC's *)
  mutable y8950 : Opl.t option;  (** an MSX-AUDIO cartridge's Y8950 FM part *)
  mutable y8950_level : int;  (** its sample being held, after its DAC *)
  mutable y8950_on : bool;  (** its I/O pin 3 lets the sound out ({!Y8950.output_enabled}) *)
  mutable y8950_periphery : Y8950.periphery;  (** the cartridge, which wires pin 3 *)
  mutable adpcm : Y8950_adpcm.t option;  (** a copy of its ADPCM unit, fed the same writes *)
  mutable adpcm_level : int;  (** the unit's sample being held ({!Y8950_adpcm.level}) *)
  mutable scc : Scc.t option;  (** the cartridge's SCC, read and never written *)
  mutable scc_weight : int;  (** 1/2016 PSG units per SCC level unit: the caller's 1/63 x [wide] *)
  mutable scc_next : int;  (** T-state of its next sample; [max_int] without it *)
  mutable scc_level : int;  (** the SCC sample being held, channels summed *)
  mutable scc_stale : bool;  (** the SCC was written since [scc_level] *)
  mutable opl3 : Opl3.t option;  (** a Moonsound's FM part *)
  mutable opl3_index : int;  (** the sample it holds *)
  mutable opl3_next : int;  (** T-state where its next sample starts; [max_int] without it *)
  mutable opl3_level : int;  (** its sample being held, weighted *)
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

let click_level high = if high then click_high else 0

(* The SCC's level holds from sample [k] to the next, and is taken again
   from the registers after a write inside it ({!Scc.output}). *)
let scc_from t scc ~weight ~at =
  let k = at / Scc.sample_cycles in
  t.scc <- Some scc;
  t.scc_weight <- weight * wide;
  t.scc_level <- Scc.output scc k;
  t.scc_stale <- false;
  t.scc_next <- (k + 1) * Scc.sample_cycles

let no_scc t =
  t.scc <- None;
  t.scc_weight <- 0;
  t.scc_level <- 0;
  t.scc_stale <- false;
  t.scc_next <- max_int

(* A YM2413 about to make the sample holding T-state [at], from its
   registers, as Ym2413.resume has it; stepped once, it holds that sample. *)
let resume_at ~at registers =
  let chip = Ym2413.resume ~sample:(at / opll_cycles) ~registers in
  Ym2413.step chip;
  chip

let opll_after at = ((at / opll_cycles) + 1) * opll_cycles

(* The Y8950 about to make the sample holding T-state [at], stepped once
   so that it holds it, as [resume_at] has a YM2413. *)
let y8950_at ~at registers =
  let chip = Opl.create ~tick:(at / opll_cycles) ~registers in
  Opl.sample chip;
  chip

type y8950 = { registers : Bytes.t; adpcm : Y8950_adpcm.t; periphery : Y8950.periphery }

let y8950_enabled periphery chip =
  Y8950.output_enabled periphery (Opl.register chip Y8950.reg_io_control) (Opl.register chip Y8950.reg_io_data)

let any_fm t = t.music <> None || t.fmpac <> None || t.y8950 <> None

let opl3_level chip =
  let l, r = Opl3.output chip in
  moonsound_fm_weight * (l + r)

(* The Moonsound's OPL3 holding the sample that holds T-state [at]. *)
let opl3_from t ~at registers =
  let k = opl3_index_at at in
  let chip = Opl3.create ~tick:k ~registers in
  Opl3.sample chip;
  t.opl3 <- Some chip;
  t.opl3_index <- k;
  t.opl3_next <- opl3_boundary (k + 1);
  t.opl3_level <- opl3_level chip

let no_opl3 t =
  t.opl3 <- None;
  t.opl3_next <- max_int;
  t.opl3_level <- 0

let adpcm_level = function Some a -> Y8950_adpcm.level a | None -> 0

let create ?music ?fmpac ?y8950 ?scc ?moonsound ~rate ~now ~psg ~click () =
  if rate <= 0 || rate > clock_hz then invalid_arg "Msx_audio.create: need 0 < rate <= 3579545";
  if now < 0 then invalid_arg "Msx_audio.create: negative T-state";
  let index = index_at rate now in
  let first = boundary rate index in
  let tick = now / Psg.tick_cycles in
  let music = Option.map (resume_at ~at:now) music in
  let fmpac = Option.map (resume_at ~at:now) fmpac in
  let adpcm = Option.map (fun y -> y.adpcm) y8950 in
  let periphery = match y8950 with Some y -> y.periphery | None -> Y8950.Music_module in
  let y8950 = Option.map (fun y -> y8950_at ~at:now y.registers) y8950 in
  let t =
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
    click = click_level click;
    music;
    fmpac;
    music_next =
      (match music, fmpac, y8950 with
       | None, None, None -> max_int
       | Some _, _, _ | None, Some _, _ | None, None, Some _ -> opll_after now);
    music_level = (match music with Some chip -> fm_level chip | None -> 0);
    fmpac_level = (match fmpac with Some chip -> fm_level chip | None -> 0);
    y8950;
    y8950_level = (match y8950 with Some chip -> Opl.mix chip | None -> 0);
    y8950_on = (match y8950 with Some chip -> y8950_enabled periphery chip | None -> false);
    y8950_periphery = periphery;
    adpcm;
    adpcm_level = adpcm_level adpcm;
    scc = None;
    scc_weight = 0;
    scc_next = max_int;
    scc_level = 0;
    scc_stale = false;
    opl3 = None;
    opl3_index = 0;
    opl3_next = max_int;
    opl3_level = 0 }
  in
  (match scc with Some (chip, weight) -> scc_from t chip ~weight ~at:now | None -> ());
  Option.iter (opl3_from t ~at:now) moonsound;
  t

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
    let v = div_round t.sum ((t.stop - t.first) * scale) in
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

let level t =
  (psg_weight * Psg.level t.psg) + (music_weight * t.music_level)
  + (fmpac_weight * t.fmpac_level) + t.click
  + (t.scc_weight * t.scc_level) + t.opl3_level
  + (if t.y8950_on then y8950_weight * (t.y8950_level + (adpcm_to_opl * t.adpcm_level)) else 0)

let render t ~until =
  (match t.scc with
   | Some scc when t.scc_stale ->
     t.scc_level <- Scc.output scc (t.at / Scc.sample_cycles);
     t.scc_stale <- false
   | Some _ | None -> ());
  while t.at < until do
    let e = min (min (min t.psg_next t.music_next) (min t.scc_next t.opl3_next)) (min t.stop until) in
    t.sum <- t.sum + (level t * (e - t.at));
    t.at <- e;
    if e = t.stop then finish t;
    if e = t.psg_next then begin
      Psg.tick t.psg;
      t.psg_next <- e + Psg.tick_cycles
    end;
    if e = t.scc_next then begin
      match t.scc with
      | Some scc ->
        t.scc_level <- Scc.output scc (e / Scc.sample_cycles);
        t.scc_next <- e + Scc.sample_cycles
      | None -> ()
    end;
    if e = t.music_next then begin
      (match t.music with
       | Some chip ->
         Ym2413.step chip;
         t.music_level <- fm_level chip
       | None -> ());
      (match t.fmpac with
       | Some chip ->
         Ym2413.step chip;
         t.fmpac_level <- fm_level chip
       | None -> ());
      (match t.y8950 with
       | Some chip ->
         Opl.sample chip;
         t.y8950_level <- Opl.mix chip
       | None -> ());
      (match t.adpcm with
       | Some a ->
         Y8950_adpcm.sync a ~at:e Y8950_adpcm.no_flags;
         t.adpcm_level <- Y8950_adpcm.level a
       | None -> ());
      t.music_next <- e + opll_cycles
    end;
    if e = t.opl3_next then begin
      match t.opl3 with
      | Some chip ->
        Opl3.sample chip;
        t.opl3_level <- opl3_level chip;
        t.opl3_index <- t.opl3_index + 1;
        t.opl3_next <- opl3_boundary (t.opl3_index + 1)
      | None -> ()
    end
  done

let catch_up t ~at name =
  if at < t.at then invalid_arg (name ^ ": T-state before the mixed position");
  render t ~until:at

let psg_write t ~at r v =
  catch_up t ~at "Msx_audio.psg_write";
  Psg.write t.psg r v

let click_write t ~at high =
  catch_up t ~at "Msx_audio.click_write";
  t.click <- click_level high

let scc_write t ~at =
  catch_up t ~at "Msx_audio.scc_write";
  t.scc_stale <- true

let set_scc t ~at scc =
  catch_up t ~at "Msx_audio.set_scc";
  match scc with
  | Some (chip, weight) -> scc_from t chip ~weight ~at
  | None -> no_scc t

let opll_write t ~at r v =
  match t.music with
  | None -> invalid_arg "Msx_audio.opll_write: no MSX-MUSIC"
  | Some chip ->
    catch_up t ~at "Msx_audio.opll_write";
    Ym2413.write_register chip r v

let fmpac_write t ~at r v =
  match t.fmpac with
  | None -> invalid_arg "Msx_audio.fmpac_write: no FM-PAC"
  | Some chip ->
    catch_up t ~at "Msx_audio.fmpac_write";
    Ym2413.write_register chip r v

let set_fmpac t ~at registers =
  catch_up t ~at "Msx_audio.set_fmpac";
  match registers with
  | Some registers ->
    let chip = resume_at ~at registers in
    let was = any_fm t in
    t.fmpac <- Some chip;
    t.fmpac_level <- fm_level chip;
    if not was then t.music_next <- opll_after at
  | None ->
    t.fmpac <- None;
    t.fmpac_level <- 0;
    if not (any_fm t) then t.music_next <- max_int

let y8950_write t ~at r v =
  match t.y8950 with
  | None -> invalid_arg "Msx_audio.y8950_write: no MSX-AUDIO"
  | Some chip ->
    catch_up t ~at "Msx_audio.y8950_write";
    Opl.write chip r v;
    Option.iter (fun a -> Y8950_adpcm.write a ~at Y8950_adpcm.no_flags r v) t.adpcm;
    if r = Y8950.reg_io_control || r = Y8950.reg_io_data then
      t.y8950_on <- y8950_enabled t.y8950_periphery chip

let set_y8950 t ~at chip =
  catch_up t ~at "Msx_audio.set_y8950";
  match chip with
  | Some { registers; adpcm; periphery } ->
    let chip = y8950_at ~at registers in
    t.y8950_periphery <- periphery;
    let was = any_fm t in
    t.y8950 <- Some chip;
    t.y8950_level <- Opl.mix chip;
    t.y8950_on <- y8950_enabled periphery chip;
    t.adpcm <- Some adpcm;
    t.adpcm_level <- Y8950_adpcm.level adpcm;
    if not was then t.music_next <- opll_after at
  | None ->
    t.y8950 <- None;
    t.y8950_level <- 0;
    t.y8950_on <- false;
    t.adpcm <- None;
    t.adpcm_level <- 0;
    if not (any_fm t) then t.music_next <- max_int

let moonsound_write t ~at r v =
  match t.opl3 with
  | None -> invalid_arg "Msx_audio.moonsound_write: no Moonsound"
  | Some chip ->
    catch_up t ~at "Msx_audio.moonsound_write";
    Opl3.write chip r v

let set_moonsound t ~at registers =
  catch_up t ~at "Msx_audio.set_moonsound";
  match registers with
  | Some registers -> opl3_from t ~at registers
  | None -> no_opl3 t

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
