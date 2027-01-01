(* The PSG synthesizer (lib/psg.ml) and the mixer (lib/msx_audio.ml) on the
   T-state grid. Expected values come from the MSX2 Technical Handbook's
   formulas (tone fc / (16 TP), noise fc / (16 NP), envelope ramp
   256 EP / fc, fc = 3579545 / 2), from the 1.5 dB volume table, from the
   R#13 shape figure, and from a shift register stepped here one step at a
   time: not from the code under test. *)

let failures = ref 0

let check name cond =
  if not cond then begin
    incr failures;
    Printf.eprintf "FAIL %s\n%!" name
  end

let clock = 3579545
let rate = 49716

(* Port bits 6-7 of R#7 as an MSX BIOS sets them; bits 0-5 are 1 = off. *)
let ports = 0x80
let all_off = ports lor 0x3f

let regs l =
  let a = Array.make 16 0 in
  List.iter (fun (r, v) -> a.(r) <- v) l;
  a

let no_opll = Array.make 64 0

let int16s b = Array.init (Bytes.length b / 2) (fun i -> Bytes.get_int16_le b (2 * i))

(* Rising crossings through the mean: one per cycle of a periodic wave. *)
let crossings a =
  let n = Array.length a in
  let mean = Array.fold_left (fun s v -> s +. float v) 0. a /. float n in
  let c = ref 0 in
  for i = 1 to n - 1 do
    if float a.(i - 1) <= mean && mean < float a.(i) then incr c
  done;
  !c

let mixer ?(now = 0) ?(rate = rate) psg = Msx_audio.create ~rate ~now ~psg:(regs psg) ~music:no_opll ~click:false ()

let run_samples a ~from ~n =
  (* past the end, for the filter holds the last samples back *)
  Msx_audio.render a ~until:(from + ((n + 64) * clock / rate));
  let s = int16s (Msx_audio.take a) in
  Array.sub s 0 (min n (Array.length s))

(* 1. The volume table is 1.5 dB a step down from 4096, 0 silent. *)
let volume_table () =
  for l = 0 to 31 do
    let want =
      if l = 0 then 0 else Float.to_int (Float.round (4096. *. (10. ** (-1.5 *. float (31 - l) /. 20.))))
    and v = Psg.volume_level l in
    check (Printf.sprintf "level %d is %d (got %d)" l want v) (v = want)
  done;
  List.iter
    (fun l ->
      check (Printf.sprintf "volume_level %d is refused" l)
        (match Psg.volume_level l with _ -> false | exception Invalid_argument _ -> true))
    [ -1; 32 ]

(* One second of output, past the first 1154 samples: the mean that is taken
   off them has the start in it, and the wave is still moving to the middle. *)
let a_second a =
  let start = 1154 in
  Array.sub (run_samples a ~from:0 ~n:(start + rate)) start rate

(* 2. A tone of period TP sounds at 3579545 / (32 TP) Hz: count its cycles
   over one second of output. *)
let tone () =
  List.iter
    (fun tp ->
      let a = mixer [ (0, tp land 0xff); (1, tp lsr 8); (7, ports lor 0x3e); (8, 15) ] in
      let s = a_second a in
      let want = float clock /. (32. *. float tp) in
      let got = crossings s in
      check (Printf.sprintf "TP %d sounds %.2f Hz (counted %d)" tp want got) (Float.abs (float got -. want) <= 1.))
    [ 1000; 254; 100; 25; 0x0fff ];
  (* period 0 sounds as 1: a 111861 Hz square, every tick flips *)
  let p0 = Psg.create ~tick:0 (regs [ (7, ports lor 0x3e); (8, 15) ]) in
  let flips = ref 0 and prev = ref (Psg.channel_level p0 0) in
  for _ = 1 to 1000 do
    Psg.tick p0;
    if Psg.channel_level p0 0 <> !prev then incr flips;
    prev := Psg.channel_level p0 0
  done;
  check (Printf.sprintf "TP 0 flips every tick (%d of 1000)" !flips) (!flips = 1000);
  (* channels B and C read their own period registers *)
  List.iter
    (fun c ->
      let a = mixer [ (2 * c, 254); (7, all_off land lnot (1 lsl c)); (8 + c, 15) ] in
      let got = crossings (a_second a) in
      check (Printf.sprintf "channel %d at TP 254 sounds 440 Hz (counted %d)" c got) (abs (got - 440) <= 1))
    [ 1; 2 ]

(* The noise register stepped here: bit 0 xor bit 3 into bit 16, from 1. *)
let lfsr_step s = (s lsr 1) lor (((s lxor (s lsr 3)) land 1) lsl 16)

(* 3. Noise: its output follows the shift register, shifting every 2 NP
   ticks; switched off, the channel holds its volume. *)
let noise () =
  List.iter
    (fun np ->
      let p = Psg.create ~tick:0 (regs [ (6, np); (7, ports lor 0x37); (8, 15) ]) in
      let s = ref 1 and same = ref true and changes = ref 0 in
      let prev = ref (Psg.channel_level p 0) in
      let ticks = 223722 in
      for k = 1 to ticks do
        Psg.tick p;
        if k mod (2 * max 1 np) = 0 then s := lfsr_step !s;
        let want = if !s land 1 = 1 then 4096 else 0 in
        if Psg.channel_level p 0 <> want then same := false;
        if Psg.channel_level p 0 <> !prev then incr changes;
        prev := Psg.channel_level p 0
      done;
      check (Printf.sprintf "NP %d: the channel follows the noise register" np) !same;
      (* the bit changes on about half the shifts: fc / (16 NP) / 2 a second *)
      let want = 111860.78 /. float (max 1 np) /. 2. in
      check
        (Printf.sprintf "NP %d: %.0f changes a second (got %d)" np want !changes)
        (Float.abs (float !changes -. want) < 0.03 *. want))
    [ 16; 4; 31; 0 ];
  let p = Psg.create ~tick:0 (regs [ (6, 4); (7, all_off); (8, 15) ]) in
  let steady = ref true in
  for _ = 1 to 10000 do
    Psg.tick p;
    if Psg.channel_level p 0 <> 4096 then steady := false
  done;
  check "noise off, tone off: the channel holds its volume" !steady;
  (* through the mixer: noise on spreads the output, noise off is flat *)
  let spread psg =
    let s = run_samples (mixer psg) ~from:0 ~n:4000 in
    Array.fold_left max min_int s - Array.fold_left min max_int s
  in
  check "noise on: the output moves" (spread [ (6, 8); (7, ports lor 0x37); (8, 15) ] > 2000);
  check "noise off: the output is flat" (spread [ (6, 8); (7, all_off); (8, 15) ] = 0)

(* 4. The 16 envelope shapes over three ramps, as the R#13 figure draws
   them: each ramp falls (31 to 0), rises (0 to 31), or holds 0 or 31. *)
type ramp = Fall | Rise | Low | High

let shapes =
  let decay_hold = [ Fall; Low; Low ] and attack_drop = [ Rise; Low; Low ] in
  [| decay_hold; decay_hold; decay_hold; decay_hold;
     attack_drop; attack_drop; attack_drop; attack_drop;
     [ Fall; Fall; Fall ]; [ Fall; Low; Low ]; [ Fall; Rise; Fall ]; [ Fall; High; High ];
     [ Rise; Rise; Rise ]; [ Rise; High; High ]; [ Rise; Fall; Rise ]; [ Rise; Low; Low ] |]

let envelope () =
  let ep = 3 in
  Array.iteri
    (fun shape ramps ->
      let p = Psg.create ~tick:0 (regs [ (7, all_off); (8, 0x10); (11, ep) ]) in
      Psg.write p 13 shape;
      let ok = ref true in
      List.iteri
        (fun r kind ->
          for i = 0 to 31 do
            let want =
              match kind with Fall -> 31 - i | Rise -> i | Low -> 0 | High -> 31
            in
            (* every tick of this step reads the step's level *)
            for _ = 1 to ep do
              if Psg.channel_level p 0 <> Psg.volume_level want then ok := false;
              Psg.tick p
            done;
            ignore r
          done)
        ramps;
      check (Printf.sprintf "shape %d draws its three ramps" shape) !ok)
    shapes;
  (* a ramp lasts 256 EP / fc = 512 EP T-states: shape 12 at EP 100 is at
     its top step just before T-state 51200 and back at 0 there *)
  let a = Msx_audio.create ~rate:clock ~now:0 ~psg:(regs [ (7, all_off); (8, 0x10); (11, 100) ]) ~music:no_opll ~click:false () in
  Msx_audio.psg_write a ~at:0 13 12;
  Msx_audio.render a ~until:52000;
  let s = int16s (Msx_audio.take a) in
  check "shape 12: the top step ends at T-state 51200" (s.(51199) = 4096 && s.(51200) = 0);
  check "shape 12: a step lasts 1600 T-states" (s.(1599) = 0 && s.(1600) = Psg.volume_level 1);
  (* writing R#13 restarts the envelope, even with the same value *)
  let p = Psg.create ~tick:0 (regs [ (7, all_off); (8, 0x10); (11, 1) ]) in
  Psg.write p 13 13;
  for _ = 1 to 40 do Psg.tick p done;
  check "shape 13 holds 31" (Psg.channel_level p 0 = 4096);
  Psg.write p 13 13;
  check "rewriting R#13 restarts the attack at 0" (Psg.channel_level p 0 = 0)

(* 5. R#7: bit c switches channel c's tone off, bit 3 + c its noise; a
   channel is high when every source it listens to is high. *)
let mixer_bits () =
  for c = 0 to 2 do
    List.iter
      (fun (tone_on, noise_on) ->
        let bits = all_off land lnot ((if tone_on then 1 lsl c else 0) lor (if noise_on then 8 lsl c else 0)) in
        let tp = 2 in
        let p =
          Psg.create ~tick:0
            (regs [ (2 * c, tp); (6, 1); (7, bits); (8, 15); (9, 15); (10, 15) ])
        in
        let s = ref 1 and ok = ref true and others = ref true in
        for k = 1 to 5000 do
          Psg.tick p;
          if k mod 2 = 0 then s := lfsr_step !s;
          let tone_high = (k / tp) land 1 = 1 and noise_high = !s land 1 = 1 in
          let high = ((not tone_on) || tone_high) && ((not noise_on) || noise_high) in
          if Psg.channel_level p c <> (if high then 4096 else 0) then ok := false;
          List.iter (fun o -> if o <> c && Psg.channel_level p o <> 4096 then others := false) [ 0; 1; 2 ]
        done;
        let name = Printf.sprintf "channel %d, tone %b, noise %b" c tone_on noise_on in
        check (name ^ ": level follows the enabled sources") !ok;
        check (name ^ ": the other channels hold") !others)
      [ (false, false); (true, false); (false, true); (true, true) ]
  done;
  (* volume 0 silences whatever the mixer says *)
  let p = Psg.create ~tick:0 (regs [ (7, ports); (8, 0) ]) in
  let quiet = ref true in
  for _ = 1 to 1000 do
    Psg.tick p;
    if Psg.level p <> 0 then quiet := false
  done;
  check "volume 0 is silent" !quiet

(* 6. A write is heard at its T-state: silent until the filter's reach, 24
   samples. From as far after it the level stands, and each sample is that
   less its part of the last 1154 samples, which is the time since the write:
   over 1000 samples a T-state weighs 4096 x 1000 / 1154 / 72 = 49. Once the
   level has stood for all 1154, it is silent again. *)
let write_timing () =
  List.iter
    (fun w ->
      let a = mixer [ (7, all_off) ] in
      Msx_audio.psg_write a ~at:w 8 15;
      Msx_audio.render a ~until:(w + 100_000);
      let s = int16s (Msx_audio.take a) in
      let at = float w *. float rate /. float clock in
      let n = Array.length s and j = Float.to_int at and window = 1154 in
      let stands = j + 26 and heard = 1000 in
      let sum = float (Array.fold_left ( + ) 0 (Array.sub s stands heard)) in
      let want =
        List.init heard (fun k -> 4096. *. (1. -. ((float (stands + k + 1) -. at) /. float window)))
        |> List.fold_left ( +. ) 0.
      in
      check (Printf.sprintf "write at %d: silent up to 25 samples before" w)
        (Array.for_all (( = ) 0) (Array.sub s 0 (j - 25)));
      check (Printf.sprintf "write at %d: the time since it sounds (%.0f, %.0f)" w sum want)
        (Float.abs (sum -. want) < 25.);
      let quiet = stands + window in
      check (Printf.sprintf "write at %d: a level that stands goes silent" w)
        (n > quiet + 100 && Array.for_all (( = ) 0) (Array.sub s quiet (n - quiet))))
    [ 10000; 10001; 10006; 10007 ];
  let a = mixer [] in
  Msx_audio.render a ~until:500;
  check "a write before the mixed position is refused"
    (match Msx_audio.psg_write a ~at:499 8 15 with
     | () -> false
     | exception Invalid_argument _ -> true)

(* 6b. What the output rate cannot carry does not fold back into it: a tone at
   27965 Hz is gone, where an average over each sample's time leaves it at
   21751 Hz. One it can carry keeps its loudness: of 11186 Hz the fundamental
   is left, 2048 x 4 / pi high. *)
let band () =
  let loudness tp =
    let a = mixer [ (0, tp); (7, ports lor 0x3e); (8, 15) ] in
    let s = Array.map float (run_samples a ~from:0 ~n:5000) in
    (* past the first 1154 samples, whose mean has the start in it *)
    let s = Array.sub s 1300 3700 in
    let n = float (Array.length s) in
    let mean = Array.fold_left ( +. ) 0. s /. n in
    (mean, sqrt (Array.fold_left (fun sum v -> sum +. ((v -. mean) ** 2.)) 0. s /. n))
  in
  let mean, rest = loudness 4 in
  check (Printf.sprintf "27965 Hz leaves nothing: mean %.1f, and %.2f" mean rest)
    (Float.abs mean < 1. && rest < 5.);
  let _, heard = loudness 10 in
  check (Printf.sprintf "11186 Hz is as loud as its fundamental (%.1f)" heard) (Float.abs (heard -. 1843.8) < 10.)

(* 7. The same writes give the same samples however often they are taken,
   and from whatever T-state sound started. A later start builds the
   generators from the grid as if the registers had held since T-state 0,
   so it matches the early run when the writes before it left no history
   the grid cannot rebuild: none at all, or only volume and mixer writes. *)
let periods =
  (* (T-state, register, value): a tone, noise, an envelope, period changes *)
  [ (1000, 7, ports lor 0x30); (1000, 0, 200); (1000, 8, 12); (5000, 2, 77); (5000, 9, 0x10);
    (5000, 11, 40); (5000, 13, 14); (90001, 6, 5); (90001, 10, 9); (150000, 0, 31); (150000, 1, 1);
    (230017, 13, 9); (300000, 8, 0) ]

(* Volume and mixer before T-state 60000, periods and envelopes after. *)
let levels_first =
  [ (500, 7, ports lor 0x08); (500, 8, 15); (700, 9, 0x0b); (40000, 10, 7); (59999, 7, ports);
    (60001, 0, 99); (60001, 4, 1); (80000, 6, 3); (80000, 11, 9); (80000, 13, 10);
    (120000, 2, 254); (200000, 9, 0x10); (310000, 13, 4) ]

(* Periods, noise and a repeating envelope held from T-state 0; later
   writes touch volume and mixer only, so any start rebuilds the state. *)
let held_from_0 =
  [ (0, 0, 200); (0, 2, 77); (0, 3, 1); (0, 4, 13); (0, 6, 9); (0, 7, ports lor 0x24);
    (0, 8, 15); (0, 9, 0x10); (0, 10, 11); (0, 11, 40); (0, 13, 14);
    (150000, 8, 9); (250000, 7, ports lor 0x18) ]

let play script ~start ~takes =
  let before = List.filter (fun (t, _, _) -> t < start) script in
  let a = mixer ~now:start (List.map (fun (_, r, v) -> (r, v)) before) in
  let out = Buffer.create 4096 in
  let stop = 400000 in
  let take_at = List.init takes (fun i -> start + ((i + 1) * (stop - start) / takes)) in
  let events =
    List.map (fun (t, r, v) -> (t, `Write (r, v))) (List.filter (fun (t, _, _) -> t >= start) script)
    @ List.map (fun t -> (t, `Take)) take_at
  in
  List.iter
    (fun (t, e) ->
      match e with
      | `Write (r, v) -> Msx_audio.psg_write a ~at:t r v
      | `Take ->
        Msx_audio.render a ~until:t;
        Buffer.add_bytes out (Msx_audio.take a))
    (List.stable_sort (fun (x, _) (y, _) -> compare x y) events);
  Buffer.to_bytes out

let is_tail ~of_ b =
  let n = Bytes.length b and m = Bytes.length of_ in
  n > 0 && n <= m && Bytes.equal b (Bytes.sub of_ (m - n) n)

let determinism () =
  List.iter
    (fun (name, script, starts) ->
      let once = play script ~start:0 ~takes:1 in
      check (name ^ ": the script makes sound") (Array.exists (fun v -> v <> 0) (int16s once));
      List.iter
        (fun takes ->
          check
            (Printf.sprintf "%s: taking %d times gives the same samples" name takes)
            (Bytes.equal (play script ~start:0 ~takes) once))
        [ 2; 7; 1000 ];
      List.iter
        (fun start ->
          check
            (Printf.sprintf "%s: starting at T-state %d gives the early run's samples" name start)
            (is_tail ~of_:once (play script ~start ~takes:3)))
        starts)
    [ ("period script", periods, [ 1; 935; 936; 997; 1000 ]);
      ("held from T-state 0", held_from_0, [ 1; 4321; 77777; 150000; 260001 ]);
      ("levels first", levels_first, [ 501; 4321; 59999; 60000; 60001 ]) ];
  (* the bound: a period change before the start leaves a phase the grid
     does not rebuild *)
  check "a period written before the start is not rebuilt"
    (not (is_tail ~of_:(play periods ~start:0 ~takes:1) (play periods ~start:4321 ~takes:1)));
  let a = mixer ~now:1000 [] in
  (* T-state 999 is in sample 13, and a jump there reaches sample 38, which is
     in the mean of 1154 samples up to sample 1191 *)
  check "sound started at T-state 1000 begins at sample 1192" (Msx_audio.next_sample a = 1192)

(* 8. The fixture (test/psg/): events.txt is a register-write stimulus at
   PSG ticks, openmsx.txt what openMSX 21.0's YM2149 played for it, per
   channel and per window of ticks: the mean, the RMS around the mean, and
   how often the signal rises through the mean. fixture.py made both.
   openMSX records one sample a tick, full level as 32767.
   - A channel with tone and noise off holds its volume: the window means
     match, through the 16 envelope shapes as well.
   - A tone: the RMS and the count match. The tone's phase is free, so a
     window with a write in it is skipped: a few ticks of an old note can
     be high on one side and low on the other.
   - Noise: openMSX's register starts wherever C-BIOS left it, so the
     sequence differs; the loudness and the rate of change match, in
     windows without a write.
   openMSX's recording runs one tick ahead of the events (its first sample
   falls on its own sample boundary), which the windows do not see. Its
   volume steps are 2^(-1/4) apart, ours 1.5 dB rounded to integers: 32
   against 33 at volume 1, so levels match within 4%, not exactly. *)
let read_lines path =
  let ic = open_in path in
  let rec go acc = match input_line ic with l -> go (l :: acc) | exception End_of_file -> close_in ic; List.rev acc in
  go []

let words l = List.filter (( <> ) "") (String.split_on_char ' ' l)

let window_stats a =
  let n = float (Array.length a) in
  let mean = Array.fold_left (fun s v -> s +. float v) 0. a /. n in
  let sq = Array.fold_left (fun s v -> s +. ((float v -. mean) ** 2.)) 0. a in
  let zc = ref 0 in
  for i = 1 to Array.length a - 1 do
    if float a.(i - 1) <= mean && mean < float a.(i) then incr zc
  done;
  (mean, sqrt (sq /. n), !zc)

type source = Hold | Tone | Noise

let openmsx () =
  let writes, stop =
    List.fold_left
      (fun (ws, stop) l ->
        match words l with
        | [ "end"; n ] -> (ws, int_of_string n)
        | [ s; r; v ] -> ((int_of_string s, int_of_string r, int_of_string v) :: ws, stop)
        | _ -> failwith ("events.txt: " ^ l))
      ([], 0) (read_lines "psg/events.txt")
  in
  let first = ref 0 and window = ref 0 and windows = ref 0 in
  let floats vs = Array.of_list (List.map float_of_string vs) in
  let theirs_mean = Array.make 3 [||] and theirs_rms = Array.make 3 [||] and theirs_zc = Array.make 3 [||] in
  List.iter
    (fun l ->
      match words l with
      | "#" :: _ -> ()
      | [ "first"; f; "window"; w; "windows"; n ] ->
        first := int_of_string f;
        window := int_of_string w;
        windows := int_of_string n
      | "mean" :: c :: vs -> theirs_mean.(int_of_string c) <- floats vs
      | "rms" :: c :: vs -> theirs_rms.(int_of_string c) <- floats vs
      | "zc" :: c :: vs -> theirs_zc.(int_of_string c) <- Array.of_list (List.map int_of_string vs)
      | _ -> failwith ("openmsx.txt: " ^ l))
    (read_lines "psg/openmsx.txt");
  check "the fixture covers the stimulus" (!windows > 0 && !first + (!windows * !window) <= stop);
  let p = Psg.create ~tick:!first (Array.make 14 0) in
  let pending = ref (List.rev writes) in
  let buf = Array.make_matrix 3 !window 0 in
  let ours = Array.init 3 (fun _ -> Array.make !windows (0., 0., 0)) in
  (* what a channel's mixer bits let through at some tick of the window *)
  let source = Array.make_matrix 3 !windows Hold in
  let written = Array.make !windows false in
  let mixer = ref 0xff in
  for k = !first to !first + (!windows * !window) - 1 do
    let w = (k - !first) / !window and i = (k - !first) mod !window in
    let rec apply () =
      match !pending with
      | (s, r, v) :: rest when s < k ->
        Psg.write p r v;
        written.(w) <- true;
        if r = 7 then mixer := v;
        pending := rest;
        apply ()
      | _ -> ()
    in
    apply ();
    for c = 0 to 2 do
      buf.(c).(i) <- Psg.channel_level p c;
      if !mixer land (8 lsl c) = 0 then source.(c).(w) <- Noise
      else if !mixer land (1 lsl c) = 0 && source.(c).(w) = Hold then source.(c).(w) <- Tone
    done;
    if i = !window - 1 then for c = 0 to 2 do ours.(c).(w) <- window_stats buf.(c) done;
    Psg.tick p
  done;
  let scale = 32767. /. float Psg.full_level in
  let near ~within ~slack theirs ours = Float.abs (theirs -. (scale *. ours)) <= (within *. theirs) +. slack in
  let held = ref 0 and toned = ref 0 and noised = ref 0 in
  for c = 0 to 2 do
    for w = 0 to !windows - 1 do
      let mean, rms, zc = ours.(c).(w) in
      let tm = theirs_mean.(c).(w) and tr = theirs_rms.(c).(w) and tz = theirs_zc.(c).(w) in
      let say what = Printf.sprintf "openMSX ch %d window %d %s: theirs %.1f/%.1f/%d, ours x%.0f %.1f/%.1f/%d" c w what tm tr tz scale (scale *. mean) (scale *. rms) zc in
      match source.(c).(w) with
      | Hold ->
        if tm > 100. then incr held;
        check (say "held level") (near ~within:0.04 ~slack:scale tm mean)
      | Tone | Noise when written.(w) -> ()
      | Tone ->
        if tr > 100. then incr toned;
        check (say "tone loudness") (near ~within:0.04 ~slack:scale tr rms);
        check (say "tone pitch") (abs (zc - tz) <= 2)
      | Noise ->
        incr noised;
        check (say "noise loudness") (near ~within:0.08 ~slack:scale tr rms);
        check (say "noise rate") (float (abs (zc - tz)) <= (3. *. sqrt (float tz)) +. 2.)
    done
  done;
  check (Printf.sprintf "openMSX: %d held, %d tone, %d noise windows" !held !toned !noised)
    (!held >= 30 && !toned >= 60 && !noised >= 20)

let () =
  openmsx ();
  volume_table ();
  tone ();
  noise ();
  envelope ();
  mixer_bits ();
  write_timing ();
  band ();
  determinism ();
  if !failures > 0 then begin
    Printf.eprintf "psg_test: %d failure(s)\n%!" !failures;
    exit 1
  end;
  print_endline "psg_test: all pass"
