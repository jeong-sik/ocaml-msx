(* Sound through the machine: Msx.start_audio / take_audio with the PSG at
   ports 0xA0-0xA1 and the YM2413 at 0x7C-0x7D, written by Z80 code or by
   Msx.port_out between instructions. *)

let failures = ref 0

let check name cond =
  if not cond then begin
    incr failures;
    Printf.eprintf "FAIL %s\n%!" name
  end

let clock = 3579545
let rate = 49716
let int16s b = Array.init (Bytes.length b / 2) (fun i -> Bytes.get_int16_le b (2 * i))

let crossings a =
  let n = Array.length a in
  let mean = Array.fold_left (fun s v -> s +. float v) 0. a /. float n in
  let c = ref 0 in
  for i = 1 to n - 1 do
    if float a.(i - 1) <= mean && mean < float a.(i) then incr c
  done;
  !c

let rms a =
  let n = float (Array.length a) in
  let mean = Array.fold_left (fun s v -> s +. float v) 0. a /. n in
  sqrt (Array.fold_left (fun s v -> s +. ((float v -. mean) ** 2.)) 0. a /. n)

(* Every page on RAM (slot 3-2, mapper segments 3-0), [code] at 0x0000, the
   CPU at T-state 0 with interrupts off. Port C is driven as a BIOS drives
   it (0x50: motor off, CAPS LED off, key click low); until then its pins
   hold their power-on ones and the key click is high. *)
let machine code =
  let t = Msx.create ~machine:{ Msx.ram_kb = 64; vram_kb = 128; roms = [ ""; ""; "" ] } in
  Msx.port_out t 0xaa 0x50;
  Msx.port_out t 0xa8 0xff;
  Msx.mem_write t 0xffff 0xaa;
  List.iteri (fun i seg -> Msx.port_out t (0xfc + i) seg) [ 3; 2; 1; 0 ];
  List.iteri (fun i b -> Msx.mem_write t i b) code;
  t

let jr_self = [ 0x18; 0xfe ]
let psg t r v = Msx.port_out t 0xa0 r; Msx.port_out t 0xa1 v
let opll t r v = Msx.port_out t 0x7c r; Msx.port_out t 0x7d v

(* A sine: the YM2413 user instrument whose modulator is silent (TL 63). *)
let sine t = List.iteri (opll t) [ 0x01; 0x21; 0x3f; 0x00; 0xf0; 0xf0; 0x00; 0x0f ]

let key_on t ch ~fnum ~blk =
  opll t (0x10 + ch) (fnum land 0xff);
  opll t (0x30 + ch) 0x00;
  opll t (0x20 + ch) (0x10 lor (blk lsl 1) lor (fnum lsr 8))

let take t = match Msx.take_audio t with Some b -> b | None -> failwith "sound is off"

(* 1. The CPU's OUT lands at its T-state: LD A,n is 8 T-states and
   OUT (n),A 12 with the MSX's M1 wait, its port cycle 9 in (z80.mli).
   R#7 = 0xBF (every source off: the channel holds its volume) at
   8 + 12 + 8 + 9 = 37, R#8 = 15 at 40 + 37 = 77. *)
let cpu_write_timing () =
  let code =
    [ 0x3e; 0x07; 0xd3; 0xa0; 0x3e; 0xbf; 0xd3; 0xa1; 0x3e; 0x08; 0xd3; 0xa0; 0x3e; 0x0f; 0xd3; 0xa1 ]
    @ jr_self
  in
  let t = machine code in
  Msx.start_audio t ~rate:clock;
  Msx.step t ~frames:1;
  let s = int16s (take t) in
  check "one sample a T-state: silent through T-state 76" (Array.for_all (( = ) 0) (Array.sub s 0 77));
  check "R#8 = 15 sounds from T-state 77" (s.(77) = Psg.full_level && s.(5000) = Psg.full_level)

(* A program that keeps writing: R#0 takes a counter every ~7700 T-states
   while channel A sounds. *)
let busy =
  [ 0x3e; 0x07; 0xd3; 0xa0; 0x3e; 0xbe; 0xd3; 0xa1;  (* R#7 = BE: tone A *)
    0x3e; 0x08; 0xd3; 0xa0; 0x3e; 0x0f; 0xd3; 0xa1;  (* R#8 = 15 *)
    0x3e; 0x00; 0xd3; 0xa0;                          (* select R#0 *)
    0x04; 0x78; 0xd3; 0xa1;                          (* 0014: INC B; LD A,B; OUT (A1),A *)
    0x11; 0x00; 0x01;                                (* LD DE,0x0100 *)
    0x1b; 0x7a; 0xb3; 0x20; 0xfb;                    (* 001B: DEC DE; LD A,D; OR E; JR NZ *)
    0x18; 0xf2 ]                                     (* JR 0014 *)

let busy_machine () =
  let t = machine busy in
  sine t;
  key_on t 0 ~fnum:0x15a ~blk:4;
  t

(* 2. Taking more or less often, or never, changes neither the samples nor
   the machine. *)
let cadence_and_snapshot () =
  let frames = 60 in
  let run every =
    let t = busy_machine () in
    Msx.start_audio t ~rate;
    let out = Buffer.create 4096 in
    for f = 1 to frames do
      Msx.step t ~frames:1;
      if f mod every = 0 || f = frames then Buffer.add_bytes out (take t)
    done;
    (Buffer.to_bytes out, t)
  in
  let once, a = run frames in
  check "the busy program makes sound" (rms (int16s once) > 500.);
  List.iter
    (fun every ->
      let b, _ = run every in
      check (Printf.sprintf "taking every %d frames gives the same samples" every) (Bytes.equal b once))
    [ 1; 7 ];
  let off = busy_machine () in
  Msx.step off ~frames;
  let never = busy_machine () in
  Msx.start_audio never ~rate;
  Msx.step never ~frames;
  check "sound on and taken: the snapshot bytes are those with sound off"
    (Msx.serialize a = Msx.serialize off);
  check "sound on, never taken: the same bytes" (Msx.serialize never = Msx.serialize off);
  check "the machines went the same way" (Msx.dump_pc a = Msx.dump_pc off);
  check "sound off: take_audio is None" (Msx.take_audio off = None && Msx.audio_clipped off = None);
  check "nothing clipped" (Msx.audio_clipped a = Some 0)

(* 3. Sound turned on later gives the samples the early machine gave from
   there, for what is written after it. *)
let later_start () =
  let a = machine jr_self and b = machine jr_self in
  Msx.start_audio a ~rate;
  Msx.step a ~frames:10;
  Msx.step b ~frames:10;
  Msx.start_audio b ~rate;
  let script t =
    psg t 7 0x80;
    psg t 0 200;
    psg t 8 0x10;
    psg t 11 30;
    psg t 13 14;
    psg t 6 7;
    sine t;
    key_on t 2 ~fnum:0x100 ~blk:5;
    Msx.step t ~frames:20;
    psg t 2 99;
    psg t 9 12;
    opll t 0x0e 0x20;
    opll t 0x16 0x20;
    opll t 0x26 0x05;
    opll t 0x36 0x02;
    opll t 0x0e 0x30;
    Msx.step t ~frames:20
  in
  let before = take a in
  script a;
  let early = Bytes.cat before (take a) in
  ignore (take b);
  script b;
  let late = take b in
  let n = Bytes.length late and m = Bytes.length early in
  check "the later machine has samples" (n > 0 && n < m);
  check "they are the early machine's last samples" (Bytes.equal late (Bytes.sub early (m - n) n))

(* 4. A restored machine starts sound fresh: a held YM2413 note is silent
   until keyed again; the PSG tone keeps its pitch. *)
let restore () =
  let a = machine jr_self in
  Msx.start_audio a ~rate;
  psg a 7 0xbe;
  psg a 0 254;
  psg a 8 10;
  sine a;
  key_on a 0 ~fnum:0x15a ~blk:5;
  Msx.step a ~frames:30;
  let saved = Msx.serialize a in
  match Msx.restore ~state:saved with
  | Error e -> check ("restore: " ^ e) false
  | Ok r ->
    check "a restored machine has sound off" (Msx.take_audio r = None);
    check "the YM2413 registers are in the snapshot" (Msx.serialize r = saved);
    Msx.start_audio r ~rate;
    Msx.step r ~frames:60;
    Msx.step a ~frames:60;
    let rs = int16s (take r) and as_ = int16s (take a) in
    let n = Array.length rs in
    let tail = Array.sub as_ (Array.length as_ - n) n in
    (* 254 is 440.4 Hz; the FM note at fnum 0x15a block 5 is about 1048 Hz *)
    let hz a = float (crossings a) *. float rate /. float (Array.length a) in
    check (Printf.sprintf "restored: the PSG tone alone, 440 Hz (%.1f)" (hz rs)) (Float.abs (hz rs -. 440.4) < 2.);
    check (Printf.sprintf "straight: the FM note is louder than the tone (%.0f vs %.0f)" (rms tail) (rms rs))
      (rms tail > 1.2 *. rms rs);
    (* key off, key on: the note sounds again *)
    opll r 0x20 ((5 lsl 1) lor 1);
    Msx.step r ~frames:1;
    ignore (take r);
    key_on r 0 ~fnum:0x15a ~blk:5;
    Msx.step r ~frames:30;
    let again = int16s (take r) in
    check (Printf.sprintf "keyed again, the FM note is back (%.0f)" (rms again)) (rms again > 1.2 *. rms rs)

(* 5. With sound off a PSG or YM2413 write allocates nothing. *)
let no_allocation () =
  let t = machine jr_self in
  let words n =
    let before = Gc.minor_words () in
    for i = 1 to n do
      Msx.port_out t 0xa0 (i land 15);
      Msx.port_out t 0xa1 i;
      Msx.port_out t 0x7c (i land 0x3f);
      Msx.port_out t 0x7d i
    done;
    Gc.minor_words () -. before
  in
  let small = words 1000 and large = words 100000 in
  check (Printf.sprintf "sound off: writes allocate nothing (%.0f vs %.0f words)" small large) (large = small)

(* 6. The YM2413 through ports 0x7C/0x7D: pitch, and rhythm off and on. *)
let ym2413_ports () =
  let t = machine jr_self in
  Msx.start_audio t ~rate;
  sine t;
  key_on t 4 ~fnum:0x100 ~blk:4;
  Msx.step t ~frames:5;
  ignore (take t);
  Msx.step t ~frames:60;
  let s = int16s (take t) in
  let want = 49716. *. 256. *. 16. /. 524288. *. float (Array.length s) /. float rate in
  check
    (Printf.sprintf "fnum 0x100 block 4 sounds %.1f cycles (counted %d)" want (crossings s))
    (Float.abs (float (crossings s) -. want) <= 1.);
  (* a write to a mirror register lands in its base *)
  let m = machine jr_self in
  opll m 0x19 0x55;
  let state = Msx.serialize m in
  let n = machine jr_self in
  opll n 0x10 0x55;
  Msx.port_out n 0x7c 0x19;
  check "0x19 is saved as 0x10" (Msx.serialize n = state);
  (* rhythm: the drums' pitches, then the bass drum key *)
  let drums t =
    List.iter (fun (r, v) -> opll t r v)
      [ (0x16, 0x20); (0x17, 0x50); (0x18, 0xc0); (0x26, 0x05); (0x27, 0x05); (0x28, 0x01); (0x36, 0x02) ]
  in
  let loudness setup =
    let t = machine jr_self in
    Msx.start_audio t ~rate;
    setup t;
    Msx.step t ~frames:10;
    rms (int16s (take t))
  in
  let off = loudness (fun t -> drums t; opll t 0x0e 0x10)
  and on = loudness (fun t -> drums t; opll t 0x0e 0x30) in
  check (Printf.sprintf "rhythm off: the bass drum key is silent (%.1f)" off) (off = 0.);
  check (Printf.sprintf "rhythm on: the bass drum sounds (%.1f)" on) (on > 100.);
  (* channel 6 keyed with the sustained sine: a melody that holds outside
     rhythm mode; in it the key plays the bass drum, which dies away *)
  let held rhythm =
    let t = machine jr_self in
    Msx.start_audio t ~rate;
    sine t;
    opll t 0x0e rhythm;
    key_on t 6 ~fnum:0x100 ~blk:4;
    Msx.step t ~frames:120;
    ignore (take t);
    Msx.step t ~frames:5;
    rms (int16s (take t))
  in
  let melody = held 0x00 and drum = held 0x20 in
  check (Printf.sprintf "rhythm off: channel 6 holds its melody (%.0f)" melody) (melody > 500.);
  check (Printf.sprintf "rhythm on: channel 6 is the bass drum, died away (%.1f)" drum) (drum < 0.01 *. melody)

(* 7. The YM2413 fixture (test/ym2413/) through the mixer: where openMSX's
   NukeYKT played one output alone, the machine's one mixed output follows
   its loudness and pitch, as ym2413_test checks the chip's outputs. *)
let read_lines path =
  let ic = open_in path in
  let rec go acc = match input_line ic with l -> go (l :: acc) | exception End_of_file -> close_in ic; List.rev acc in
  go []

let words l = List.filter (( <> ) "") (String.split_on_char ' ' l)

let fixture () =
  let writes, stop =
    List.fold_left
      (fun (ws, stop) l ->
        match words l with
        | [ "end"; n ] -> (ws, int_of_string n)
        | [ s; r; v ] -> ((int_of_string s, int_of_string r, int_of_string v) :: ws, stop)
        | _ -> failwith ("events.txt: " ^ l))
      ([], 0) (read_lines "ym2413/events.txt")
  in
  let first = ref 0 and window = ref 0 and windows = ref 0 in
  let theirs_rms = Array.make Ym2413.outputs [||] and theirs_zc = Array.make Ym2413.outputs [||] in
  List.iter
    (fun l ->
      match words l with
      | "#" :: _ -> ()
      | [ "first"; f; "window"; w; "windows"; n ] ->
        first := int_of_string f;
        window := int_of_string w;
        windows := int_of_string n
      | "rms" :: o :: vs -> theirs_rms.(int_of_string o) <- Array.of_list (List.map float_of_string vs)
      | "zc" :: o :: vs -> theirs_zc.(int_of_string o) <- Array.of_list (List.map int_of_string vs)
      | _ -> failwith ("nukeykt.txt: " ^ l))
    (read_lines "ym2413/nukeykt.txt");
  (* the data write of chip sample s lands half a sample in, as fixture.py
     times it; the chip uses it from sample s + 1. The recording has no filter
     and keeps its mean, so the mix is taken as it is, one sample a T-state,
     and each chip sample is read where it ends. *)
  let a = Msx_audio.create ~rate:clock ~now:0 ~psg:(Array.make 16 0) ~music:(Array.make 64 0) ~click:false () in
  let pending = ref (List.rev writes) in
  let chip_sample i =
    let rec write () =
      match !pending with
      | (s, r, v) :: rest when s = i ->
        Msx_audio.opll_write a ~at:((s * 72) + 36) r v;
        pending := rest;
        write ()
      | _ -> ()
    in
    write ();
    Msx_audio.render a ~until:((i + 1) * 72);
    Bytes.get_int16_le (Msx_audio.take a) (2 * 71)
  in
  let s = Array.init stop chip_sample in
  (* fixture.py's loudness keeps the mean in, which a half sine has *)
  let loudness seg =
    sqrt (Array.fold_left (fun sum v -> sum +. (float v *. float v)) 0. seg /. float (Array.length seg))
  in
  let stats w =
    let seg = Array.sub s (!first + (w * !window)) !window in
    (loudness seg, crossings seg)
  in
  let noise = [ 10; 11; 13 ] in
  let alone =
    List.filter_map
      (fun w ->
        match List.filter (fun o -> theirs_rms.(o).(w) > 1.) (List.init Ym2413.outputs Fun.id) with
        | [ o ] when theirs_rms.(o).(w) > 300. -> Some (w, o)
        | _ -> None)
      (List.init !windows Fun.id)
  in
  let ratios = List.map (fun (w, o) -> theirs_rms.(o).(w) /. fst (stats w)) alone |> List.sort compare in
  let median l = List.nth l (List.length l / 2) in
  let pitched = List.filter (fun (_, o) -> not (List.mem o noise)) alone in
  let off =
    List.map (fun (w, o) -> abs (snd (stats w) - theirs_zc.(o).(w))) pitched |> List.sort compare
  in
  check (Printf.sprintf "fixture: %d windows with one output alone" (List.length alone)) (List.length alone > 200);
  check (Printf.sprintf "fixture: one scale with openMSX (x%.2f)" (median ratios))
    (median ratios >= 14.5 && median ratios <= 17.5);
  check (Printf.sprintf "fixture: 90%% of windows within 25%% of that scale")
    (let lo = median ratios *. 0.75 and hi = median ratios *. 1.25 in
     List.length (List.filter (fun r -> r >= lo && r <= hi) ratios) * 10 >= List.length ratios * 9);
  check (Printf.sprintf "fixture: pitch follows openMSX (median off by %d)" (median off)) (median off <= 2);
  check (Printf.sprintf "fixture: pitch follows openMSX (90%% off by %d or less)"
           (List.nth off (List.length off * 9 / 10)))
    (List.nth off (List.length off * 9 / 10) <= 25)

(* 8. The YM2413 on its grid, sample for sample, against a chip run from
   reset: at one output sample a T-state, T-state c sounds chip sample
   c / 72, and a write at T-state w is first heard in chip sample
   w / 72 + 1. The PSG holds its three channels at volume 15 (tone and
   noise off: 3 x 4096). The YM2413 plays its six melody channels in phase
   with the five drums, whose sum passes 32767: those samples read 32767
   and each is counted. *)
let fm_sum c =
  let s = ref 0 in
  for i = 0 to Ym2413.outputs - 1 do
    s := !s + Ym2413.output c i
  done;
  !s

let loud =
  List.mapi (fun r v -> (r, v)) [ 0x21; 0x21; 0x3f; 0x00; 0xf0; 0xf0; 0x00; 0x0f ]
  @ List.concat_map (fun ch -> [ (0x10 + ch, 0x70); (0x30 + ch, 0x00) ]) [ 0; 1; 2; 3; 4; 5 ]
  @ [ (0x16, 0x89); (0x26, 0x0e); (0x17, 0xed); (0x27, 0x05); (0x18, 0x27); (0x28, 0x04);
      (0x36, 0x00); (0x37, 0x00); (0x38, 0x00) ]
  @ List.map (fun ch -> (0x20 + ch, 0x19)) [ 0; 1; 2; 3; 4; 5 ]
  @ [ (0x0e, 0x3f) ]

let opll_grid_and_clipping () =
  let psg = Array.make 16 0 in
  psg.(7) <- 0xbf;
  List.iter (fun r -> psg.(r) <- 15) [ 8; 9; 10 ];
  let psg_level = 3 * Psg.full_level in
  List.iter
    (fun now ->
      let base = now - (now mod 72) + 72 in
      (* the loud setting at once, then writes on, just after and just
         before a chip sample's first T-state *)
      let writes =
        List.map (fun (r, v) -> (now + 5, r, v)) loud
        @ [ (base + (72 * 200), 0x10, 0x50); (base + (72 * 250) + 1, 0x21, 0x09);
            (base + (72 * 300) - 1, 0x0e, 0x20); (base + (72 * 350), 0x0e, 0x00) ]
      in
      let until = base + (72 * 400) in
      let a = Msx_audio.create ~rate:clock ~now ~psg ~music:(Array.make 64 0) ~click:false () in
      List.iter (fun (w, r, v) -> Msx_audio.opll_write a ~at:w r v) writes;
      Msx_audio.render a ~until;
      let got = int16s (Msx_audio.take a) in
      let chip = Ym2413.create () and pending = ref writes in
      let fm = Array.make ((until / 72) + 1) 0 in
      for i = 0 to until / 72 do
        let rec apply () =
          match !pending with
          | (w, r, v) :: rest when w / 72 < i ->
            Ym2413.write_register chip r v;
            pending := rest;
            apply ()
          | _ -> ()
        in
        apply ();
        Ym2413.step chip;
        fm.(i) <- fm_sum chip
      done;
      let clipped = ref 0 and mismatch = ref None in
      Array.iteri
        (fun k v ->
          let c = now + k in
          let level = psg_level + fm.(c / 72) in
          let want = if level > 32767 then (incr clipped; 32767) else level in
          if v <> want && !mismatch = None then mismatch := Some (c, v, want))
        got;
      check (Printf.sprintf "from T-state %d: one sample per T-state (%d)" now (Array.length got))
        (Array.length got = until - now);
      check
        (match !mismatch with
         | None -> Printf.sprintf "from T-state %d: every sample is the chip's on its grid" now
         | Some (c, v, w) -> Printf.sprintf "from T-state %d: T-state %d reads %d, the chip says %d" now c v w)
        (!mismatch = None);
      check (Printf.sprintf "from T-state %d: %d samples clip, %d counted" now !clipped (Msx_audio.clipped a))
        (!clipped > 0 && !clipped < Array.length got / 2 && Msx_audio.clipped a = !clipped))
    [ 0; (72 * 1000) + 5 ]

(* 9. The CPU's OUT to 0x7D lands at its port cycle too. After LD A,n and
   OUT (n),A (8 and 12 T-states with the M1 wait) and seven NOPs (5 each),
   the key-on's OUT (7D),A starts at T-state 63 and writes at 72: chip
   sample 2 is the first to hear it, where a write at the instruction's
   start would reach sample 1. *)
let cpu_opll_timing () =
  let key = 0x10 lor (4 lsl 1) lor (0x15a lsr 8) in
  let code = [ 0x3e; 0x20; 0xd3; 0x7c ] @ List.init 7 (fun _ -> 0x00) @ [ 0x3e; key; 0xd3; 0x7d ] @ jr_self in
  let t = machine code in
  let setup = [ (0x10, 0x5a); (0x30, 0x00) ] @ List.mapi (fun r v -> (r, v)) [ 0x01; 0x21; 0x3f; 0x00; 0xf0; 0xf0; 0x00; 0x0f ] in
  List.iter (fun (r, v) -> opll t r v) setup;
  Msx.start_audio t ~rate:clock;
  Msx.step t ~frames:1;
  let got = take t in
  let reference at =
    let regs = Array.make 64 0 in
    List.iter (fun (r, v) -> regs.(r) <- v) setup;
    let a = Msx_audio.create ~rate:clock ~now:0 ~psg:(Array.make 16 0) ~music:regs ~click:false () in
    Msx_audio.opll_write a ~at 0x20 key;
    Msx_audio.render a ~until:(Bytes.length got / 2);
    Msx_audio.take a
  in
  check "the CPU's key-on is the mixer's write at T-state 72" (Bytes.equal got (reference 72));
  check "and not one at the OUT's first T-state" (not (Bytes.equal got (reference 63)));
  check "the key-on sounds" (rms (int16s got) > 100.)

let () =
  cpu_write_timing ();
  opll_grid_and_clipping ();
  cpu_opll_timing ();
  cadence_and_snapshot ();
  later_start ();
  restore ();
  no_allocation ();
  ym2413_ports ();
  fixture ();
  check "rate 0 is refused"
    (match Msx.start_audio (machine jr_self) ~rate:0 with () -> false | exception Invalid_argument _ -> true);
  let h = Msx.wav_header ~rate ~data_bytes:1000 in
  check "WAV header: RIFF, 16-bit mono, the rate and the data length"
    (Bytes.sub_string h 0 4 = "RIFF" && Bytes.sub_string h 8 8 = "WAVEfmt " && Bytes.get_int16_le h 22 = 1
     && Bytes.get_int32_le h 24 = Int32.of_int rate && Bytes.get_int16_le h 34 = 16
     && Bytes.sub_string h 36 4 = "data" && Bytes.get_int32_le h 40 = 1000l
     && Bytes.get_int32_le h 4 = 1036l);
  let refused f = match f () with _ -> false | exception Invalid_argument _ -> true in
  check "WAV header: the largest data the 32-bit sizes hold"
    (Bytes.get_int32_le (Msx.wav_header ~rate ~data_bytes:(0xffff_ffff - 36)) 4 = -1l);
  check "WAV header: a negative, a too large size, a rate of 0 are refused"
    (refused (fun () -> Msx.wav_header ~rate ~data_bytes:(-1))
     && refused (fun () -> Msx.wav_header ~rate ~data_bytes:(0xffff_ffff - 35))
     && refused (fun () -> Msx.wav_header ~rate:0 ~data_bytes:0));
  if !failures > 0 then begin
    Printf.eprintf "msx_sound_test: %d failure(s)\n%!" !failures;
    exit 1
  end;
  print_endline "msx_sound_test: all pass"
