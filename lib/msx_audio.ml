(* The levels of the PSG, the key click and the FM chips on the T-state
   grid, brought down to the output rate. See msx_audio.mli for the grids and
   msx.mli for where the weights come from. *)

let clock_hz = 3579545
let opll_cycles = 72

let sample_max = 32767
let sample_min = -32768

(* The mix is summed in 1/[scale] of a PSG level unit so that every weight
   is a whole number: the key click's 65024/21 asks for 21, the FM-PAC's
   13/9 of MSX-MUSIC for 9, the Moonsound's mix levels (sixteenths), its
   two sides' mean (halves) and its wave part's 1/32768 against its FM
   part's 1/4096 (eighths) for 256; 63 x 256 holds them all. Scaling
   every weight by one factor leaves every rounded sample as it was. The
   PSG and MSX-MUSIC's YM2413 weigh 1, as they did before the click came.
   The weights below were worked out at 63 and are kept so, times
   [wide]. *)
let wide = 256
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

(* A cartridge's 8-bit DAC per step. openMSX 22.0 scales a step by 256/32768
   (DACSound8U.cc, SoundDevice's default) and gives a ROM cartridge volume 9000
   (HardwareConfig::createRomConfig) against the PSG's 21000, whose channel at
   volume 15 is 4096 here: 63 x 4096 x 9000 / 128 / 21000 = 864. Recorded
   there, a square wave from 0x00 to 0xFF is 0.854 of a PSG channel's. *)
let dac_weight = 864 * wide

(* The Moonsound per unit of each side of its FM part (outputs A and B)
   and of its wave part, at a mix level of [m] sixteenths. openMSX 21.0
   gives the Moonsound volume 17000 (share/extensions/moonsound.xml)
   against the PSG's 21000; it scales the YMF262 by 1/4096
   (YMF262::getAmplificationFactorImpl), where a channel at full volume
   is about 4084, as one is here, and the wave part's 16-bit samples by
   1/32768 (SoundDevice's default). The mono mix is the two sides' mean:
   63 x 256 x 17/21 / 2 / 16 = 408 for the FM part, an eighth of that
   for the wave part. *)
let moonsound_fm_unit = 408
let moonsound_wave_unit = 51

(* The YMF278B's mix levels F8h (FM) and F9h (wave), bits 0-2 left and
   3-5 right: 0, -3, -6, .. -18 dB and off, in sixteenths, -3 dB taken as
   3/4 (YMF262::setMixLevel, YMF278::setMixLevel). They start at 1Bh
   (-9 dB) and 0. *)
let mix_sixteenths = [| 16; 12; 8; 6; 4; 3; 2; 0 |]
let mix_left reg = mix_sixteenths.(reg land 7)
let mix_right reg = mix_sixteenths.((reg lsr 3) land 7)

(* A grid of [num]/[den] T-states a sample: sample [k] holds from the
   first T-state at or after [k * num / den], computed without forming the
   product. *)
let grid_boundary ~num ~den k = ((k / den) * num) + ((((k mod den) * num) + den - 1) / den)

(* The sample holding T-state [c]: the last k with [grid_boundary k <= c],
   [floor (c * den / num)]. *)
let grid_index_at ~num ~den c = ((c / num) * den) + ((c mod num) * den / num)

(* The YMF278B's OPL3 makes a sample every 684 clocks of 33.8688 MHz:
   13602271/188160 T-states (about 72.29); its wave part every 768:
   715909/8820 T-states (about 81.17, 44100 Hz). *)
let opl3_boundary = grid_boundary ~num:13602271 ~den:188160
let opl3_index_at = grid_index_at ~num:13602271 ~den:188160
let wave_boundary = grid_boundary ~num:715909 ~den:8820
let wave_index_at = grid_index_at ~num:715909 ~den:8820

(* The mixed level is a staircase: it holds between T-states and jumps at
   some. Its samples at the output rate are those of the staircase through a
   low-pass filter, so a jump is not one between two samples: it spreads over
   the samples around it as the filter's step response, and the samples are
   the sum of the jumps' responses. A kernel holds what a jump of 1 adds to
   each sample's rise over the one before, in 1/[unity], for a jump in each of
   [phases] parts of a sample's period. A row adds up to [unity] exactly, so a
   level that holds comes out as it is however many jumps led to it.

   openMSX's default resampler (ResampleHQ) is such a filter as well. This one
   is a sinc under a Kaiser window, [reach] periods to each side, half-way
   down at [cutoff] of the output rate. Past 0.45 of it, short of the half
   that folds back, the window alone leaves -80 dB; placing a jump within
   1/1024 of a period leaves some -60. #139 measured this cutoff and reach
   against openMSX's own output. *)
type kernel = {
  before : int;  (** samples before the jump's own that it reaches *)
  taps : int;  (** samples it reaches in all *)
  rises : int array;  (** [taps] for each phase *)
}

let unity = 1 lsl 20
let phases = 512
let reach = 24
let cutoff = 0.4

(* 0.1102 (80 - 8.7), Kaiser's shape for 80 dB *)
let kaiser_shape = 7.857

let bessel_i0 x =
  let q = x *. x /. 4. in
  let rec sum k term total =
    if term < 1e-15 *. total then total
    else
      let term = term *. q /. (k *. k) in
      sum (k +. 1.) term (total +. term)
  in
  sum 1. 1. 1.

let low_pass =
  (* The step response at every half phase: [grid] to a period *)
  let grid = 2 * phases in
  let edge = reach * grid in
  let impulse x =
    let a = 2. *. cutoff *. Float.pi *. x and w = x /. float reach in
    sin a /. a *. bessel_i0 (kaiser_shape *. sqrt (1. -. (w *. w)))
  in
  let area = Array.make (edge + 1) 0. in
  for i = 1 to edge do
    area.(i) <- area.(i - 1) +. impulse ((float i -. 0.5) /. float grid)
  done;
  let response u =
    let half = area.(min (abs u) edge) /. area.(edge) *. float (unity / 2) in
    (unity / 2) + Float.to_int (Float.round (if u < 0 then -.half else half))
  in
  (* Sample [j]'s instant is the middle of its period; a jump [phase] parts
     into period [n] counts from the middle of its part. *)
  let taps = (2 * reach) + 2 in
  let rise phase tap =
    let u = ((tap - reach) * grid) + phases - ((2 * phase) + 1) in
    response u - response (u - grid)
  in
  { before = reach; taps; rises = Array.init (phases * taps) (fun i -> rise (i / taps) (i mod taps)) }

(* One sample a T-state: every jump is on a sample, and nothing is filtered. *)
let as_it_is = { before = 0; taps = 1; rises = [| unity |] }

(* A PSG channel swings between 0 and its volume, so the mix stands off the
   middle while anything sounds, and a recording that starts or stops there
   clicks. Each sample therefore goes out less the mean of the last
   [mean_window] before it, itself among them: 1024 at 44100 Hz, 23 ms. A
   level that holds that long comes out as 0.

   openMSX takes the mean off with y(n) = x(n) - x(n-1) + 511/512 y(n-1)
   (MSXMixer), whose tail never quite ends: a sample would hang on everything
   since power-on. A mean over a span is known in full once the span has gone
   by, so a sound started late gives the samples of one started early. Of
   spans of 512, 1024 and 2048, 1024 came closest to openMSX's filter on a
   model of three PSG channels (#139). *)
let mean_window rate = max 1 (((rate * 1024) + 22050) / 44100)

(* The jumps' rises wait for their samples in a ring, longer than [taps]. *)
let ring = 64

type moon = {
  opl3 : Opl3.t;
  wave : Ymf278_synth.t;
  mutable opl3_index : int;  (** the sample the OPL3 holds *)
  mutable fm_level : int;  (** its sample, weighted by F8h *)
  mutable wave_level : int;  (** the wave part's sample, weighted by F9h *)
}

type t = {
  rate : int;
  kernel : kernel;
  first_index : int;  (** the first sample [take] returns *)
  mutable index : int;  (** the next sample to finish *)
  waiting : int array;  (** by sample, modulo [ring]: its rise over the one before *)
  mutable sum : int;  (** the sample before [index], in 1/([scale] x [unity]) units *)
  mutable held : int;  (** the level whose jumps are all in [waiting] and [sum] *)
  recent : int array;
      (** the last samples in 1/[scale] units, before their mean goes; empty
          when it stays *)
  mutable recent_at : int;  (** where the oldest of them stands *)
  mutable recent_sum : int;
  mutable at : int;  (** the first T-state not mixed *)
  out : Buffer.t;
  mutable clipped : int;
  psg : Psg.t;
  mutable psg_next : int;  (** T-state of the next PSG tick *)
  mutable click : int;  (** the key click's level now, in 1/scale units *)
  mutable dac : int;  (** a cartridge's DAC, in steps from its middle *)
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
  mutable scc_weight : int;  (** 1/16128 PSG units per SCC level unit: the caller's 1/63 x [wide] *)
  mutable scc_next : int;  (** T-state of its next sample; [max_int] without it *)
  mutable scc_level : int;  (** the SCC sample being held, channels summed *)
  mutable scc_stale : bool;  (** the SCC was written since [scc_level] *)
  mutable moon : moon option;  (** a Moonsound *)
  mutable opl3_next : int;  (** T-state where its OPL3's next sample starts; [max_int] without it *)
  mutable wave_next : int;  (** and its wave part's *)
}

(* The output sample in whose period T-state [c] falls, [c * rate / clock_hz],
   and the part of that period, of [phases]. The product is not formed: it
   passes 2^62 after some 300 days of machine time at 49716 Hz. *)
let period rate c = ((c / clock_hz) * rate) + ((c mod clock_hz) * rate / clock_hz)
let phase rate c = (c mod clock_hz) * rate mod clock_hz * phases / clock_hz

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

(* The mixed level from T-state [at] on *)
let level t =
  (psg_weight * Psg.level t.psg) + (music_weight * t.music_level)
  + (fmpac_weight * t.fmpac_level) + t.click
  + (t.scc_weight * t.scc_level) + (dac_weight * t.dac)
  + (match t.moon with Some m -> m.fm_level + m.wave_level | None -> 0)
  + (if t.y8950_on then y8950_weight * (t.y8950_level + (adpcm_to_opl * t.adpcm_level)) else 0)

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

type moonsound = { fm : Bytes.t; wave : Ymf278.t }

let moon_fm_level (m : moon) =
  let a, b = Opl3.output m.opl3 and mix = Ymf278_synth.register m.wave Ymf278.reg_fm_mix in
  moonsound_fm_unit * ((mix_left mix * a) + (mix_right mix * b))

let moon_wave_level (m : moon) =
  let l, r = Ymf278_synth.output m.wave and mix = Ymf278_synth.register m.wave Ymf278.reg_wave_mix in
  moonsound_wave_unit * ((mix_left mix * l) + (mix_right mix * r))

(* The Moonsound's OPL3 holding the sample that holds T-state [at], and
   its wave part about to make the sample after the one that holds it,
   which is silent: every slot starts off. The wave part's chip is a
   copy, so what the sound feeds it never reaches the machine's. *)
let moon_from t ~at { fm; wave } =
  let k = opl3_index_at at in
  let opl3 = Opl3.create ~tick:k ~registers:fm in
  Opl3.sample opl3;
  let j = wave_index_at at + 1 in
  let m = { opl3; wave = Ymf278_synth.create ~index:j (Ymf278.copy wave); opl3_index = k; fm_level = 0; wave_level = 0 } in
  m.fm_level <- moon_fm_level m;
  t.moon <- Some m;
  t.opl3_next <- opl3_boundary (k + 1);
  t.wave_next <- wave_boundary j

let no_moon t =
  t.moon <- None;
  t.opl3_next <- max_int;
  t.wave_next <- max_int

let adpcm_level = function Some a -> Y8950_adpcm.level a | None -> 0

let create ?music ?fmpac ?y8950 ?scc ?moonsound ?(dac = 0) ~rate ~now ~psg ~click () =
  if rate <= 0 || rate > clock_hz then invalid_arg "Msx_audio.create: need 0 < rate <= 3579545";
  if now < 0 then invalid_arg "Msx_audio.create: negative T-state";
  let kernel, window = if rate = clock_hz then as_it_is, 0 else low_pass, mean_window rate in
  (* What jumped before [now] is not known here, so neither are the samples it
     reaches, nor the means they are in. Nothing did before T-state 0. *)
  let first_index =
    if now = 0 then 0 else period rate (now - 1) + kernel.taps - kernel.before + max 0 (window - 1)
  in
  let tick = now / Psg.tick_cycles in
  let music = Option.map (resume_at ~at:now) music in
  let fmpac = Option.map (resume_at ~at:now) fmpac in
  let adpcm = Option.map (fun y -> y.adpcm) y8950 in
  let periphery = match y8950 with Some y -> y.periphery | None -> Y8950.Music_module in
  let y8950 = Option.map (fun y -> y8950_at ~at:now y.registers) y8950 in
  let t =
  { rate;
    kernel;
    first_index;
    index = period rate now - kernel.before;
    waiting = Array.make ring 0;
    sum = 0;
    held = 0;
    recent = Array.make window 0;
    recent_at = 0;
    recent_sum = 0;
    at = now;
    out = Buffer.create 4096;
    clipped = 0;
    psg = Psg.create ~tick psg;
    psg_next = (tick + 1) * Psg.tick_cycles;
    click = click_level click;
    dac;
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
    moon = None;
    opl3_next = max_int;
    wave_next = max_int }
  in
  (match scc with Some (chip, weight) -> scc_from t chip ~weight ~at:now | None -> ());
  Option.iter (moon_from t ~at:now) moonsound;
  t.held <- level t;
  t.sum <- t.held * unity;
  Array.fill t.recent 0 window t.held;
  t.recent_sum <- window * t.held;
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
  let slot = t.index land (ring - 1) in
  t.sum <- t.sum + t.waiting.(slot);
  t.waiting.(slot) <- 0;
  let level = div_round t.sum unity and window = Array.length t.recent in
  if window > 0 then begin
    t.recent_sum <- t.recent_sum + level - t.recent.(t.recent_at);
    t.recent.(t.recent_at) <- level;
    t.recent_at <- (if t.recent_at + 1 = window then 0 else t.recent_at + 1)
  end;
  if t.index >= t.first_index then begin
    let v =
      if window = 0 then div_round level scale
      else div_round ((window * level) - t.recent_sum) (window * scale)
    in
    let v =
      if v > sample_max then (t.clipped <- t.clipped + 1; sample_max)
      else if v < sample_min then (t.clipped <- t.clipped + 1; sample_min)
      else v
    in
    Buffer.add_int16_le t.out v
  end;
  t.index <- t.index + 1

(* Finish the samples that a jump in period [n] or later does not reach. *)
let finish_before t n =
  while t.index < n - t.kernel.before do finish t done

(* The level now holds from [at] on: if that is a jump, hand it to the samples
   it reaches. *)
let follow t =
  let now = level t in
  if now <> t.held then begin
    let { before; taps; rises } = t.kernel in
    let n = period t.rate t.at and row = phase t.rate t.at * taps and jump = now - t.held in
    finish_before t n;
    for tap = 0 to taps - 1 do
      let slot = (n - before + tap) land (ring - 1) in
      t.waiting.(slot) <- t.waiting.(slot) + (jump * rises.(row + tap))
    done;
    t.held <- now
  end

let render t ~until =
  (match t.scc with
   | Some scc when t.scc_stale ->
     t.scc_level <- Scc.output scc (t.at / Scc.sample_cycles);
     t.scc_stale <- false
   | Some _ | None -> ());
  while t.at < until do
    follow t;
    let e = min (min (min t.psg_next t.music_next) (min t.scc_next t.opl3_next)) (min until t.wave_next) in
    t.at <- e;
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
    (match t.moon with
     | Some m ->
       if e = t.opl3_next then begin
         Opl3.sample m.opl3;
         m.fm_level <- moon_fm_level m;
         m.opl3_index <- m.opl3_index + 1;
         t.opl3_next <- opl3_boundary (m.opl3_index + 1)
       end;
       if e = t.wave_next then begin
         Ymf278_synth.sample m.wave;
         m.wave_level <- moon_wave_level m;
         t.wave_next <- wave_boundary (Ymf278_synth.index m.wave)
       end
     | None -> ())
  done;
  finish_before t (period t.rate t.at)

let catch_up t ~at name =
  if at < t.at then invalid_arg (name ^ ": T-state before the mixed position");
  render t ~until:at

let psg_write t ~at r v =
  catch_up t ~at "Msx_audio.psg_write";
  Psg.write t.psg r v

let click_write t ~at high =
  catch_up t ~at "Msx_audio.click_write";
  t.click <- click_level high

let dac_write t ~at level =
  catch_up t ~at "Msx_audio.dac_write";
  t.dac <- level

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
  match t.moon with
  | None -> invalid_arg "Msx_audio.moonsound_write: no Moonsound"
  | Some m ->
    catch_up t ~at "Msx_audio.moonsound_write";
    Opl3.write m.opl3 r v

(* A mix level written moves the level being held at once
   (SoundDevice::setSoftwareVolume). *)
let moonsound_wave_write t ~at r v =
  match t.moon with
  | None -> invalid_arg "Msx_audio.moonsound_wave_write: no Moonsound"
  | Some m ->
    catch_up t ~at "Msx_audio.moonsound_wave_write";
    Ymf278_synth.write m.wave r v;
    if r = Ymf278.reg_fm_mix then m.fm_level <- moon_fm_level m
    else if r = Ymf278.reg_wave_mix then m.wave_level <- moon_wave_level m

let moonsound_wave_read t r =
  match t.moon with
  | None -> invalid_arg "Msx_audio.moonsound_wave_read: no Moonsound"
  | Some m -> Ymf278_synth.read m.wave r

let set_moonsound t ~at moonsound =
  catch_up t ~at "Msx_audio.set_moonsound";
  match moonsound with
  | Some s -> moon_from t ~at s
  | None -> no_moon t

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
