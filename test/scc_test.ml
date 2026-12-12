(* The Konami SCC (Scc), its cartridges in slot 2 and its sound in the mix.

   Expected values come from openMSX 21.0 src/sound/SCC.cc,
   src/memory/RomKonamiSCC.cc and src/sound/MSXSCCPlusCart.cc:
   - a sample every 32 T-states; a channel moves to its next waveform byte
     every period + 1 counts of 32 a sample: 3579545 / (32 (period + 1)) Hz;
   - a channel plays (byte * volume) asr 4, the five summed; channel 5
     plays channel 4's waveform outside Plus mode; a period of 8 or less
     stops the count;
   - 0x3F at 0x9000 opens the SCC at 0x9800-0x9FFF.
   Several checks are ported from ocaml-msx #69, #138 and #143, moved from
   their per-tick chip to sample indices on the T-state grid. *)

let failures = ref 0

let check name cond =
  if not cond then begin
    incr failures;
    Printf.eprintf "FAIL %s\n%!" name
  end

let samples_per_second = 3579545 / Scc.sample_cycles

(* --- 1. The chip: its output at sample k as a function of the registers. *)

let chip ?(mode = Scc.Real) () =
  let t = Scc.create ~mode:Real in
  Scc.set_mode t mode;
  t

let wr t ?(at = 0) a v = Scc.write t ~at a v
let wave t ch bytes = List.iteri (fun i b -> wr t ((ch * 32) + i) b) bytes
let fill t ch b = wave t ch (List.init 32 (fun _ -> b))
let ramp t ch = wave t ch (List.init 32 (fun i -> i * 4))
let square t ch = wave t ch (List.init 32 (fun i -> if i < 16 then 0x7f else 0x80))

let period t ?(at = 0) ?(base = 0x80) ch p =
  wr t ~at (base + (2 * ch)) (p land 0xff);
  wr t ~at (base + 1 + (2 * ch)) (p lsr 8)

let volume t ch v = wr t (0x8a + ch) v
let enable t mask = wr t 0x8f mask
let outputs t ~from n = Array.init n (fun i -> Scc.output t (from + i))

let rising a =
  let n = ref 0 in
  for i = 1 to Array.length a - 1 do
    if a.(i - 1) < 0 && a.(i) >= 0 then incr n
  done;
  !n

let playing ?(vol = 15) setup =
  let t = chip () in
  setup t;
  volume t 0 vol;
  enable t 0x01;
  t

let chip_real () =
  let t = chip () in
  check "power-up waveform reads 0xFF" (Scc.read t ~at:0 0x00 = 0xff && Scc.read t ~at:0 0x7f = 0xff);
  check "power-up is silent" (Array.for_all (( = ) 0) (outputs t ~from:0 1000));
  let t = chip () in
  period t 0 100;
  enable t 0x01;
  check "power-up volume 15 plays 0xFF as (-1 * 15) asr 4 = -1" (Scc.output t 9 = -1);
  (* period 253: 3579545 / (32 * 254) = 440.4 Hz *)
  let t = playing (fun t -> square t 0; period t 0 253) in
  let a = outputs t ~from:0 samples_per_second in
  let e = rising a in
  check (Printf.sprintf "channel 1 at 440 Hz (got %d)" e) (e = 440 || e = 441);
  check "square highs are (127 * 15) asr 4 = 119" (Array.exists (( = ) 119) a);
  check "square lows are (-128 * 15) asr 4 = -120" (Array.exists (( = ) (-120)) a);
  let t = playing (fun t -> square t 0; period t 0 0x3ff) in
  let e = rising (outputs t ~from:0 samples_per_second) in
  check (Printf.sprintf "period 0x3FF: bits 8-11 from 0x81, 109 Hz (got %d)" e) (e = 109 || e = 110);
  let dc byte vol = Scc.output (playing ~vol (fun t -> fill t 0 byte; period t 0 100)) 199 in
  check "0x7F at volume 15 is 119" (dc 0x7f 15 = 119);
  check "0x7F at volume 8 is 63" (dc 0x7f 8 = 63);
  check "0x80 at volume 15 is -120" (dc 0x80 15 = -120);
  check "0xFF at volume 1 is (-1) asr 4 = -1" (dc 0xff 1 = -1);
  check "volume 0 is silence" (dc 0x7f 0 = 0);
  let t = chip () in
  for ch = 0 to 3 do fill t ch 0x7f done;
  for ch = 0 to 4 do period t ch 100; volume t ch 15 done;
  enable t 0x1f;
  check "five channels at 119 sum to 595" (Scc.output t 99 = 595);
  let t = chip () in
  fill t 3 0x40;
  period t 4 100;
  volume t 4 15;
  enable t 0x10;
  check "channel 5 plays channel 4's waveform" (Scc.output t 99 = (0x40 * 15) asr 4);
  let t = playing (fun t -> fill t 0 0x7f; period t 0 100) in
  enable t 0x00;
  check "a disabled channel plays 0" (Array.for_all (( = ) 0) (outputs t ~from:0 100));
  let held p =
    let a = outputs (playing (fun t -> ramp t 0; period t 0 p)) ~from:0 2000 in
    Array.for_all (( = ) a.(0)) a
  in
  check "period 8 stops the waveform" (held 8);
  check "period 9 runs it" (not (held 9));
  (* Period 31 steps one byte a sample from sample 1, the first after the
     write at T-state 0. A disabled channel's position runs on: enabled, it
     plays byte 20 at sample 21. *)
  let t = chip () in
  ramp t 0;
  period t 0 31;
  check "the count runs while disabled" (Scc.output t 21 = 0 && (enable t 0x01; Scc.output t 21 = (20 * 4 * 15) asr 4));
  (* 0x90-0x9F repeat 0x80-0x8F *)
  let t = chip () in
  fill t 0 0x7f;
  wr t 0x90 100;
  wr t 0x9a 15;
  wr t 0x9f 0x01;
  check "0x90-0x9F mirror 0x80-0x8F" (Scc.output t 99 = 119);
  (* Bits 0-1 of the deformation register cut the period at its write. *)
  let freq deform p =
    let t = chip () in
    square t 0;
    wr t 0xe0 deform;
    period t 0 p;
    volume t 0 15;
    enable t 0x01;
    rising (outputs t ~from:0 samples_per_second)
  in
  check "deform bit 1: period 0x1FD plays as 0xFD" (freq 0x02 0x1fd = freq 0x00 0xfd);
  check "deform bit 0: period 0x900 plays as 0x09" (freq 0x01 0x900 = freq 0x00 0x09);
  check "deform bits 0+1 act as bit 1" (freq 0x03 0x1fd = freq 0x00 0xfd)

(* A write shows from its T-state on. A period write at T-state [at] plays
   the byte the channel restarts at from [at], and its count starts at the
   first sample after [at]; with deformation bit 5 that byte is 0. *)
let chip_timing () =
  let byte k = (k * 4 * 15) asr 4 in
  let stepping () = playing (fun t -> ramp t 0; period t 0 31) in
  let t = stepping () in
  check "period 31 from T-state 0: byte k at sample k + 1"
    (Scc.output t 1 = byte 0 && Scc.output t 8 = byte 7 && Scc.output t 32 = byte 31);
  List.iter
    (fun at ->
      let t = stepping () in
      check "sample 10 plays byte 9" (Scc.output t 10 = byte 9);
      period t ~at 0 31;
      check (Printf.sprintf "a rewrite at T-state %d plays byte 10 through sample 11" at)
        (Scc.output t 10 = byte 10 && Scc.output t 11 = byte 10 && Scc.output t 12 = byte 11))
    [ 320; 351 ];
  let t = stepping () in
  period t ~at:352 0 31;
  check "one at T-state 352 plays byte 11 through sample 12"
    (Scc.output t 11 = byte 11 && Scc.output t 12 = byte 11 && Scc.output t 13 = byte 12);
  (* period 3199: a byte lasts 100 samples; a rewrite 50 samples in holds
     byte 0 for 100 more *)
  let t = playing (fun t -> ramp t 0; period t 0 3199) in
  period t ~at:(50 * 32) 0 3199;
  check "a period write restarts the byte's count"
    (Scc.output t 150 = byte 0 && Scc.output t 151 = byte 1);
  let t = playing (fun t -> ramp t 0; period t 0 20) in
  wr t ~at:(500 * 32) 0xe0 0x20;
  period t ~at:(500 * 32) 0 20;
  check "deform bit 5: a period write restarts at byte 0" (Scc.output t 500 = 0 && Scc.output t 501 = 0)

let chip_reads () =
  let t = chip () in
  wr t 0x05 0x12;
  check "waveform reads back" (Scc.read t ~at:0 0x05 = 0x12);
  check "0x80-0xDF read 0xFF" (Scc.read t ~at:0 0x80 = 0xff && Scc.read t ~at:0 0xa0 = 0xff);
  wr t 0xc0 0x40;
  wr t 0x06 0x33;
  check "Real: 0xC0-0xDF writes are ignored" (Scc.read t ~at:0 0x06 = 0x33);
  wr t 0x61 0x34;
  ignore (Scc.read t ~at:0 0xe0);
  wr t 0x05 0x56;
  wr t 0x61 0x78;
  wr t 0xe0 0x00;
  check "after a 0xE0 read the waveforms were read-only"
    (Scc.read t ~at:0 0x05 = 0x12 && Scc.read t ~at:0 0x61 = 0x34);
  (* deform 0x40 turns what the CPU reads, a byte every period + 1
     T-states from the deformation write: period 10, 22 T-states, 2 *)
  let t = chip () in
  ramp t 0;
  period t 0 10;
  wr t ~at:1000 0xe0 0x40;
  check "deform 0x40 turns the read-back waveform"
    (Scc.read t ~at:1022 0x00 = 2 * 4 && Scc.read t ~at:1022 0x01 = 3 * 4 && Scc.read t ~at:1021 0x00 = 4);
  wr t ~at:1030 0xe0 0x40;
  check "an unchanged deformation value keeps the timer" (Scc.read t ~at:1033 0x00 = 3 * 4);
  wr t ~at:1040 0xe0 0x41;
  check "a changed one restarts it" (Scc.read t ~at:1040 0x00 = 0)

let chip_modes () =
  let t = chip ~mode:Compatible () in
  wr t 0xe0 0x40;
  wr t 0x00 0x11;
  check "Compatible: 0xE0 is not the deformation register" (Scc.read t ~at:0 0x00 = 0x11);
  wr t 0xc0 0x40;
  wr t 0x00 0x22;
  check "Compatible: 0xC0 is" (Scc.read t ~at:0 0x00 = 0x11);
  let t = chip ~mode:Compatible () in
  wr t 0x65 0x5a;
  check "Compatible: waveform 5 reads at 0xA0" (Scc.read t ~at:0 0xa5 = 0x5a);
  wr t 0xa5 0x33;
  check "Compatible: 0xA0 is read-only" (Scc.read t ~at:0 0xa5 = 0x5a);
  check "Real: 0xA0 reads 0xFF" (let r = chip () in wr r 0x65 0x5a; Scc.read r ~at:0 0xa5 = 0xff);
  let t = chip ~mode:Compatible () in
  ignore (Scc.read t ~at:0 0xc0);
  wr t 0x00 0x44;
  check "Compatible: a read at 0xC0 locks the waveforms" (Scc.read t ~at:0 0x00 = 0xff);
  let t = chip ~mode:Compatible () in
  ignore (Scc.read t ~at:0 0xe0);
  wr t 0x00 0x44;
  check "Compatible: a read at 0xE0 does nothing" (Scc.read t ~at:0 0x00 = 0x44);
  let real = chip () in
  wr real 0xe0 0x80;
  wr real 0x60 0x12;
  check "Real: deformation 0x80 locks waveform 4" (Scc.read real ~at:0 0x60 = 0xff);
  let plus = chip ~mode:Plus () in
  wr plus 0xc0 0x80;
  wr plus 0x60 0x12;
  check "Plus: deformation bit 7 is ignored" (Scc.read plus ~at:0 0x60 = 0x12);
  let t = chip ~mode:Plus () in
  wr t 0x80 0x20;
  wr t 0x60 0x10;
  check "Plus: waveform 4 stays out of 5" (Scc.read t ~at:0 0x80 = 0x20 && Scc.read t ~at:0 0x60 = 0x10);
  for i = 0 to 31 do wr t (0x80 + i) 0x40 done;
  period t ~base:0xa0 4 100;
  wr t 0xae 15;
  wr t 0xaf 0x10;
  check "Plus: channel 5 plays its own waveform" (Scc.output t 99 = (0x40 * 15) asr 4);
  check "Plus: 0xA0 reads 0xFF" (Scc.read t ~at:0 0xa0 = 0xff);
  (* 0x40 turns channel 4 at channel 5's period outside Plus mode, at its
     own in Plus mode. Periods 99 and 199 over 16000 T-states: 160 bytes
     (byte 0) or 80 (byte 16). *)
  let turned (mode : Scc.mode) =
    let t = chip ~mode () in
    ramp t 3;
    let base = match mode with Plus -> 0xa0 | Real | Compatible -> 0x80 in
    period t ~base 3 99;
    period t ~base 4 199;
    wr t (match mode with Real -> 0xe0 | Compatible | Plus -> 0xc0) 0x40;
    Scc.read t ~at:16000 0x60
  in
  check "Compatible: channel 4 turns at channel 5's period" (turned Compatible = 16 * 4);
  check "Plus: channel 4 turns at its own period" (turned Plus = 0);
  let t = chip ~mode:Plus () in
  Scc.power_up t;
  wr t 0x65 0x5a;
  check "power-up puts an SCC-I back in Compatible mode" (Scc.read t ~at:0 0xa5 = 0x5a)

(* A stopped channel (period 8 or less) holds the level latched at its
   period write, as openMSX's out[] does; SCC sample players rely on it. *)
let chip_latch () =
  let t = chip () in
  fill t 0 0x7f;
  volume t 0 15;
  enable t 0x01;
  period t ~at:100 0 8;
  check "a stopped channel holds the level of its period write"
    (Scc.output t 100 = 119 && Scc.output t 100_000 = 119);
  fill t 0 0x80;
  check "a waveform write does not reach a stopped channel" (Scc.output t 1000 = 119);
  volume t 0 8;
  check "nor a volume write" (Scc.output t 1000 = 119);
  period t ~at:2000 0 8;
  check "the next period write latches the new level: (-128 * 8) asr 4" (Scc.output t 1000 = -64);
  enable t 0x00;
  enable t 0x01;
  check "disabled, a stopped channel drops to 0" (Scc.output t 1000 = 0);
  period t ~at:3000 0 8;
  check "until its next period write" (Scc.output t 1000 = -64);
  enable t 0x00;
  period t ~at:4000 0 8;
  enable t 0x01;
  check "a period write while disabled latches 0" (Scc.output t 1000 = 0);
  (* deformation bit 5 restarts at byte 0 and latches it *)
  let t = chip () in
  ramp t 0;
  volume t 0 15;
  enable t 0x01;
  period t 0 31;
  wr t 0xe0 0x20;
  (* one write: at sample 101 the channel was on byte 4, 16 * 15 asr 4 = 15 *)
  wr t ~at:3200 0x80 8;
  check "a stopped channel with deformation bit 5 latches byte 0" (Scc.output t 5000 = 0);
  (* the deformation timer *)
  let t = chip () in
  ramp t 0;
  period t 0 99;
  wr t ~at:0 0xe0 0x60;
  period t ~at:5000 0 99;
  check "a period write with deformation bit 5 restarts the rotation timer"
    (Scc.read t ~at:5300 0x00 = 3 * 4);
  (* Real deformation 0x80 turns waveforms 4 and 5 at their own periods;
     0x40 turns waveform 4 at channel 5's *)
  let turned deform =
    let t = chip () in
    ramp t 3;
    period t 3 99;
    period t 4 49;
    wr t ~at:0 0xe0 deform;
    Scc.read t ~at:300 0x60
  in
  check "Real: deformation 0x80 turns waveform 4 at its own period" (turned 0x80 = 3 * 4);
  check "Real: 0x40 turns it at channel 5's" (turned 0x40 = 6 * 4);
  let t = chip () in
  ignore (Scc.read t ~at:0 0xff);
  wr t 0x00 0x12;
  check "Real: a read at 0xFF writes the deformation register too" (Scc.read t ~at:0 0x00 = 0xff);
  let t = chip ~mode:Compatible () in
  ignore (Scc.read t ~at:0 0xdf);
  wr t 0x00 0x12;
  check "Compatible: so does a read at 0xDF" (Scc.read t ~at:0 0x00 = 0xff)

let chip_state () =
  let t = playing (fun t -> ramp t 0; period t 0 77) in
  wave t 1 (List.init 32 (fun i -> 0x70 - (i * 3)));
  period t 1 300;
  wr t 0x8b 9;
  enable t 0x03;
  wr t ~at:5100 0xe0 0x42;
  period t ~at:6000 1 0x1ff;
  let w = State_codec.writer () in
  Scc.write_state w t;
  let r = State_codec.reader (State_codec.finish w) in
  let q = Scc.create ~mode:Real in
  Scc.read_state r q;
  State_codec.end_of_input r;
  check "a restored SCC has the same output" (outputs t ~from:100 50_000 = outputs q ~from:100 50_000);
  (* (9000 - 5100) / 78 = 50 bytes turned; from T-state 0 it would be 115 *)
  check "and turns its read-back from the same T-state"
    (Scc.read q ~at:9000 0x00 = Scc.read t ~at:9000 0x00 && Scc.read q ~at:9000 0x00 = 18 * 4)

(* --- 2. The mix (Msx_audio) with an SCC. *)

let rate = 44100
let psg_silent = Array.make 16 0
let int16s b = Array.init (Bytes.length b / 2) (fun i -> Bytes.get_int16_le b (2 * i))

let mix_weight () =
  let t = playing (fun t -> fill t 0 0x7f; period t 0 100) in
  let a = Msx_audio.create ~scc:(t, 864) ~rate ~now:0 ~psg:psg_silent ~click:false () in
  Msx_audio.render a ~until:100_000;
  let s = int16s (Msx_audio.take a) in
  check "119 at weight 864 is 119 x 864 / 63 = 1632" (s.(10) = 1632 && s.(1000) = 1632)

(* A script of SCC writes. Started at [now], a mix gives the samples a mix
   running from T-state 0 gave from there, however often it is taken. *)
let script =
  [ (100, 0x00, 0x7f); (100, 0x01, 0x40); (100, 0x02, 0x80); (100, 0x8a, 15); (100, 0x8f, 0x03);
    (700, 0x80, 40); (700, 0x81, 0); (900, 0x82, 0x20); (901, 0x83, 1); (905, 0x8b, 9);
    (20_000, 0x8a, 7); (20_010, 0x8f, 0x02); (20_031, 0x8f, 0x03); (20_032, 0x05, 0x99);
    (20_040, 0x8a, 12); (20_100, 0x8b, 15); (20_128, 0x8b, 4); (20_170, 0x80, 9);
    (30_000, 0xe0, 0x20); (30_016, 0x80, 41); (45_000, 0x8b, 3); (45_001, 0x82, 0x10);
    (60_000, 0x80, 7); (61_000, 0x80, 200) ]

let run_script ~now ~takes =
  let chip = chip () in
  ramp chip 1;
  let out = Buffer.create 4096 in
  let mix = ref None in
  let start () = mix := Some (Msx_audio.create ~scc:(chip, 864) ~rate ~now ~psg:psg_silent ~click:false ()) in
  let take_at at =
    match !mix with
    | Some a -> Msx_audio.render a ~until:at; Buffer.add_bytes out (Msx_audio.take a)
    | None -> ()
  in
  let pending = ref takes in
  List.iter
    (fun (at, r, v) ->
      if !mix = None && at > now then start ();
      List.iter (fun x -> if x <= at then take_at x) !pending;
      pending := List.filter (fun x -> x > at) !pending;
      (match !mix with Some a -> Msx_audio.scc_write a ~at | None -> ());
      Scc.write chip ~at r v)
    script;
  if !mix = None then start ();
  take_at 100_000;
  Buffer.to_bytes out

let mix_late_and_cadence () =
  let once = run_script ~now:0 ~takes:[] in
  check "the script sounds" (Array.exists (fun v -> abs v > 500) (int16s once));
  check "taking at other times gives the same samples"
    (Bytes.equal once (run_script ~now:0 ~takes:[ 905; 20_031; 20_032; 44_999; 77_777 ]));
  (* Starts every 3 T-states over 20000-20300, so some first output samples
     begin inside the SCC sample a write changed, and some at its start:
     output sample 248 starts at T-state 20129, inside SCC sample 629
     (20128-20159), just after the volume write at 20128. *)
  let starts = List.init 100 (fun i -> 20_000 + (3 * i)) @ [ 30_001; 45_000; 60_001 ] in
  let differ =
    List.filter
      (fun now ->
        let late = run_script ~now ~takes:[] in
        let n = Bytes.length late and m = Bytes.length once in
        not (n > 0 && n < m && Bytes.equal late (Bytes.sub once (m - n) n)))
      starts
  in
  check
    (Printf.sprintf "a mix started late gives the early mix's last samples (differs from %s)"
       (String.concat "," (List.map string_of_int differ)))
    (differ = [])

(* --- 3. The cartridges in slot 2. *)

let machine () = Msx.create_with ~msx_music:false ~machine:{ Msx.ram_kb = 64; vram_kb = 128; roms = [ ""; ""; "" ] }
let rd = Msx.mem_read
let mw = Msx.mem_write

(* pages 1 and 2 on slot 2, pages 0 and 3 on slot 3 *)
let slot2 t = Msx.port_out t 0xa8 0xeb

let konami_scc () =
  let t = machine () in
  Msx.load_cartridge ~mapper:Msx.Konami_scc t (String.make 0x20000 '\x00');
  slot2 t;
  t

let cart_konami_scc () =
  let t = konami_scc () in
  mw t 0x9800 0x12;
  check "without 0x3F at 0x9000 the window is ROM" (rd t 0x9800 = 0x00);
  mw t 0x9000 0x3f;
  check "0x3F at 0x9000 opens the SCC window" (rd t 0x9800 = 0xff);
  mw t 0x9800 0x12;
  check "a write lands in the SCC" (rd t 0x9800 = 0x12);
  check "the window repeats every 256 bytes" (rd t 0x9f00 = 0x12);
  check "0x8000-0x97FF stay ROM" (rd t 0x9700 = 0x00);
  mw t 0x9000 0x7f;
  check "only the low six bits count" (rd t 0x9800 = 0x12);
  mw t 0x9000 0x00;
  check "another bank value closes the window" (rd t 0x9800 = 0x00);
  (* the empty SCC cartridge: no ROM, 0xFF outside the SCC *)
  let t = machine () in
  Msx.load_cartridge ~mapper:Msx.Scc_cart t "";
  slot2 t;
  check "empty SCC cart: slot 2 reads 0xFF" (rd t 0x4000 = 0xff && rd t 0x9800 = 0xff);
  mw t 0x9800 0x12;
  mw t 0x9000 0x3f;
  check "empty SCC cart: closed, a write was dropped" (rd t 0x9800 = 0xff);
  mw t 0x9800 0x12;
  check "empty SCC cart: open, the SCC answers" (rd t 0x9800 = 0x12);
  check "empty SCC cart: refuses a ROM"
    (match Msx.load_cartridge ~mapper:Msx.Scc_cart t "x" with exception Invalid_argument _ -> true | () -> false)

let plus_cart ?(preload = "") kind =
  let t = machine () in
  Msx.load_cartridge ~mapper:(Msx.Scc_plus kind) t preload;
  slot2 t;
  Msx.port_out t 0xa8 0xe8;
  t

let mode_reg = 0xbffe

let cart_scc_plus () =
  let t = plus_cart Snatcher in
  mw t 0x9000 0x3f;
  mw t 0x9860 0x5a;
  check "fresh SCC+: Compatible mode shows waveform 5 at 0xA0" (rd t 0x98a0 = 0x5a);
  Msx.load_cartridge ~mapper:Msx.Konami_scc t (String.make 0x20000 '\xff');
  mw t 0x9000 0x3f;
  mw t 0x9860 0x5a;
  check "a Konami SCC cart after it has the Real chip: 0xA0 reads 0xFF" (rd t 0x98a0 = 0xff);
  mw t 0x9800 0x12;
  Msx.load_cartridge ~mapper:Msx.Konami_scc t (String.make 0x20000 '\xff');
  mw t 0x9000 0x3f;
  check "a new SCC cart starts at power-up" (rd t 0x9800 = 0xff);
  let t = plus_cart Snatcher in
  check "RAM powers up 0xFF" (rd t 0x4000 = 0xff && rd t 0xbffd = 0xff);
  mw t 0x4000 0x12;
  check "mode 0: window 0 is not RAM" (rd t 0x4000 = 0xff);
  mw t mode_reg 0x10;
  mw t 0x4000 0x12;
  mw t 0xa000 0x34;
  check "mode bit 4: every window is RAM" (rd t 0x4000 = 0x12 && rd t 0xa000 = 0x34);
  mw t 0x5000 3;
  check "mode bit 4: 0x5000 is RAM, not a register" (rd t 0x5000 = 3 && rd t 0x4000 = 0x12);
  mw t mode_reg 0x00;
  mw t 0x7000 0;
  check "mapper register 1 at 0x7000 picks block 0" (rd t 0x6000 = 0x12);
  mw t 0x7000 0x10;
  check "register bits above 4 are ignored" (rd t 0x6000 = 0x12);
  mw t 0x7000 8;
  check "Snatcher: block 8 is not there" (rd t 0x6000 = 0xff);
  Msx.port_out t 0xa8 0xea;
  check "outside 0x4000-0xBFFF reads 0xFF" (rd t 0x0000 = 0xff);
  let ram_window bits w =
    let t = plus_cart Expanded in
    mw t mode_reg bits;
    let a = 0x4000 + (w * 0x2000) + 0x100 in
    mw t a 0x5a;
    rd t a = 0x5a
  in
  check "mode bit 0: window 0" (ram_window 0x01 0 && not (ram_window 0x01 1));
  check "mode bit 1: window 1" (ram_window 0x02 1 && not (ram_window 0x02 0));
  check "mode bit 2 alone leaves window 2" (not (ram_window 0x04 2));
  check "mode bits 2 and 5: window 2" (ram_window 0x24 2);
  check "window 3 needs bit 4" ((not (ram_window 0x2f 3)) && ram_window 0x10 3);
  let t = plus_cart ~preload:"\x77" Sd_snatcher in
  check "SD Snatcher: register 0 is empty" (rd t 0x4000 = 0xff);
  mw t 0x5000 8;
  check "SD Snatcher: register 8 is block 0 (preloaded)" (rd t 0x4000 = 0x77);
  let t = plus_cart ~preload:(String.make 0x1e000 '\000' ^ "\x99") Expanded in
  mw t 0xb000 15;
  check "expanded: register 15 is the last block" (rd t 0xa000 = 0x99);
  let t = plus_cart Snatcher in
  mw t 0x9800 0x21;
  check "SCC closed: 0x9800 is RAM-side" (rd t 0x9800 = 0xff);
  mw t 0x9000 0x3f;
  mw t 0x9800 0x21;
  check "register 2 = 0x3F opens the SCC at 0x9800" (rd t 0x9800 = 0x21);
  mw t mode_reg 0x20;
  check "Plus mode closes 0x9800" (rd t 0x9800 = 0xff);
  mw t 0xb000 0x80;
  mw t 0xb800 0x31;
  check "Plus mode: register 3 bit 7 opens the SCC at 0xB800" (rd t 0xb800 = 0x31);
  mw t 0xb000 0x00;
  check "and without it 0xB800 is RAM-side" (rd t 0xb800 = 0xff);
  let t = plus_cart Snatcher in
  mw t 0x9000 0xbf;
  mw t 0x9800 0x21;
  check "Compatible: register 2's bits 6-7 do not close the SCC" (rd t 0x9800 = 0x21);
  (* RAM comes before the SCC: in RAM mode a write in the open SCC window
     lands in RAM while reads still see the SCC (openMSX writeMem) *)
  let t = plus_cart Expanded in
  mw t 0x9000 0x3f;
  mw t 0x9800 0x11;
  mw t mode_reg 0x10;
  mw t 0x9800 0x22;
  check "RAM mode: a write in the SCC window leaves the SCC" (rd t 0x9800 = 0x11);
  mw t mode_reg 0x00;
  mw t 0x9000 0x0f;
  check "and lands in RAM" (rd t 0x9800 = 0x22);
  (* the disk interface has slot 3-3: boot_disk leaves a sound cart in
     slot 2 *)
  let booted mapper =
    let t = machine () in
    Msx.load_cartridge ~mapper t "";
    Msx.load_disk ~interface_rom:false t (String.make 737280 '\000');
    match Msx.boot_disk t with
    | Error e -> failwith e
    | Ok () -> Msx.cart_mapper t
  in
  check "boot_disk keeps an SCC+ cart" (booted (Msx.Scc_plus Snatcher) = Msx.Scc_plus Snatcher);
  check "and an empty SCC cart" (booted Msx.Scc_cart = Msx.Scc_cart);
  check "too many bytes for the RAM are refused"
    (match Msx.load_cartridge ~mapper:(Msx.Scc_plus Snatcher) t (String.make 0x10001 'x') with
     | exception Invalid_argument _ -> true
     | () -> false)

(* --- 4. The machine: sound, snapshots, saves. *)

(* A program in RAM (page 0) that opens the SCC and rewrites channel 1's
   period low byte and volume with a counter every ~6900 T-states. *)
let busy =
  [ 0x3e; 0x3f; 0x32; 0x00; 0x90;  (* 00 LD A,3F; LD (9000),A *)
    0x04; 0x78;                    (* 05 loop: INC B; LD A,B *)
    0x32; 0x80; 0x98;              (* 07 LD (9880),A *)
    0x32; 0x8a; 0x98;              (* 0A LD (988A),A *)
    0x11; 0x00; 0x01;              (* 0D LD DE,0100 *)
    0x1b; 0x7a; 0xb3; 0x20; 0xfb;  (* 10 wait: DEC DE; LD A,D; OR E; JR NZ,wait *)
    0x18; 0xee ]                   (* 15 JR loop *)

let jr_self = [ 0x18; 0xfe ]

(* Page 0 and 3 on RAM (3-2), pages 1 and 2 on the cartridge. *)
let program_machine ?(mapper = Msx.Konami_scc) code =
  let t = machine () in
  (match mapper with
   | Msx.Konami_scc -> Msx.load_cartridge ~mapper t (String.make 0x20000 '\x00')
   | m -> Msx.load_cartridge ~mapper:m t "");
  Msx.port_out t 0xaa 0x50;
  Msx.port_out t 0xa8 0xff;
  mw t 0xffff 0xaa;
  List.iteri (fun i seg -> Msx.port_out t (0xfc + i) seg) [ 3; 2; 1; 0 ];
  List.iteri (fun i b -> mw t i b) code;
  Msx.port_out t 0xa8 0xeb;
  mw t 0x9000 0x3f;
  for i = 0 to 31 do mw t (0x9800 + i) (i * 8) done;
  mw t 0x9881 0;
  mw t 0x988f 0x01;
  t

let take t = match Msx.take_audio t with Some b -> b | None -> Bytes.empty

let machine_sound () =
  let dc mapper =
    let t = program_machine ~mapper jr_self in
    for i = 0 to 31 do mw t (0x9800 + i) 0x7f done;
    mw t 0x9880 100;
    mw t 0x988a 15;
    Msx.start_audio t ~rate;
    Msx.step t ~frames:1;
    (int16s (take t)).(100)
  in
  check "Konami SCC cart: 119 x 864 / 63 is 1632" (dc Msx.Konami_scc = 1632);
  check "empty SCC cart: 119 x 1104 / 63 is 2085" (dc Msx.Scc_cart = 2085);
  let t = program_machine ~mapper:(Msx.Scc_plus Snatcher) jr_self in
  for i = 0 to 31 do mw t (0x9800 + i) 0x7f done;
  mw t 0x9880 100;
  mw t 0x988a 15;
  mw t 0x988f 0x01;
  Msx.start_audio t ~rate;
  Msx.step t ~frames:1;
  check "SCC+ cart: 119 x 1248 / 63 is 2357" ((int16s (take t)).(100) = 2357);
  (* plugged with sound on, the cart joins the mix; unplugged, it leaves *)
  let t = program_machine jr_self in
  Msx.load_cartridge t (String.make 0x8000 '\000');
  Msx.start_audio t ~rate;
  Msx.step t ~frames:1;
  check "a plain cart has no SCC" (Array.for_all (( = ) 0) (int16s (take t)));
  Msx.load_cartridge ~mapper:Msx.Scc_cart t "";
  mw t 0x9000 0x3f;
  for i = 0 to 31 do mw t (0x9800 + i) 0x7f done;
  mw t 0x9880 100;
  mw t 0x988f 0x01;
  Msx.step t ~frames:1;
  let s = int16s (take t) in
  check "plugged with sound on, the SCC sounds" (s.(Array.length s - 1) = 2085);
  Msx.load_cartridge t (String.make 0x8000 '\000');
  Msx.step t ~frames:1;
  (* the first sample straddles the unplugging *)
  let s = int16s (take t) in
  check "unplugged, silence" (Array.for_all (( = ) 0) (Array.sub s 1 (Array.length s - 1)))

let machine_rules ?(mapper = Msx.Konami_scc) () =
  let name = Rom_db.mapper_name mapper in
  let check what = check (name ^ ": " ^ what) in
  let frames = 30 in
  let run every =
    let t = program_machine ~mapper busy in
    Msx.start_audio t ~rate;
    let out = Buffer.create 4096 in
    for f = 1 to frames do
      Msx.step t ~frames:1;
      if f mod every = 0 || f = frames then Buffer.add_bytes out (take t)
    done;
    (Buffer.to_bytes out, t)
  in
  let once, a = run frames in
  check "the busy program sounds" (Array.exists (fun v -> abs v > 500) (int16s once));
  check "taking every frame gives the same samples" (Bytes.equal once (fst (run 1)));
  let off = program_machine ~mapper busy in
  Msx.step off ~frames;
  check "sound on: the snapshot bytes are those with sound off" (Msx.serialize a = Msx.serialize off);
  (* sound started 10 frames late gives the early machine's last samples *)
  let b = program_machine ~mapper busy in
  Msx.step b ~frames:10;
  Msx.start_audio b ~rate;
  Msx.step b ~frames:(frames - 10);
  let late = take b in
  let n = Bytes.length late and m = Bytes.length once in
  check "a machine started late gives the early one's last samples"
    (n > 0 && n < m && Bytes.equal late (Bytes.sub once (m - n) n));
  (* a restored machine with sound started plays what the original plays *)
  let t = program_machine ~mapper busy in
  Msx.step t ~frames:10;
  (match Msx.restore ~state:(Msx.serialize t) with
   | Error e -> check ("restore: " ^ e) false
   | Ok r ->
     Msx.start_audio t ~rate;
     Msx.start_audio r ~rate;
     Msx.step t ~frames:10;
     Msx.step r ~frames:10;
     check "a restored SCC plays the same samples" (Bytes.equal (take t) (take r)));
  let t = program_machine ~mapper jr_self in
  (* the deformation register: 0xE0 in Real mode, 0xC0 in Compatible *)
  let deform = match mapper with Msx.Scc_plus _ -> 0x98c0 | _ -> 0x98e0 in
  let words n =
    let before = Gc.minor_words () in
    for i = 1 to n do
      mw t 0x9880 i;
      mw t 0x988a i;
      mw t (0x9800 + (i land 31)) i;
      mw t deform (i land 0xc0);
      mw t mode_reg 0
    done;
    Gc.minor_words () -. before
  in
  let small = words 1000 and large = words 100_000 in
  check (Printf.sprintf "sound off: SCC writes allocate nothing (%.0f vs %.0f words)" small large)
    (large = small)

let header = 10 + 1 + 16

let reenvelope version payload =
  "OCAML-MSX\000" ^ String.make 1 (Char.chr version) ^ Digest.string payload ^ payload

(* What format 11 appends: the SCC+ mode register and the SCC; then what
   later formats append (format 12's empty slot 1 tag, format 13's disk
   interface tag, format 14's MSX-AUDIO flag). *)
let v11_bytes = 8 + (8 * ((5 * 32) + (5 * 3) + 3 + (5 * 3)))
let after_v11 = 8 + 8 + 1

let as_format_10 state =
  reenvelope 10 (String.sub state header (String.length state - header - v11_bytes - after_v11))

let saves () =
  let restored state = match Msx.restore ~state with Ok t -> t | Error e -> failwith e in
  let t = program_machine busy in
  Msx.step t ~frames:5;
  let state = Msx.serialize t in
  check "a format 11 state keeps the SCC" (Msx.serialize (restored state) = state);
  let r = restored (as_format_10 state) in
  check "a format 10 state restores the SCC at power-up"
    (Msx.cart_mapper r = Msx.Konami_scc && rd r 0x9800 = 0xff && rd r 0x988f = 0xff);
  let empty = program_machine ~mapper:Msx.Scc_cart jr_self in
  let state = Msx.serialize empty in
  check "the empty SCC cart is format 11's mapper 9"
    (Msx.cart_mapper (restored state) = Msx.Scc_cart);
  check "a format 10 state cannot name mapper 9" (Result.is_error (Msx.restore ~state:(as_format_10 state)));
  let plus = plus_cart Expanded in
  mw plus mode_reg 0x30;
  mw plus 0x4000 0x5a;
  mw plus mode_reg 0x20;
  let state = Msx.serialize plus in
  let r = restored state in
  check "an SCC+ cart keeps its RAM, mode register and Plus mode"
    (Msx.serialize r = state && rd r 0x4000 = 0x5a
     && (mw r 0xb000 0x80; mw r 0xb880 0x22; rd r 0xb880 = 0x22));
  let forge state f =
    let p = Bytes.of_string (String.sub state header (String.length state - header - after_v11)) in
    f p;
    Msx.restore ~state:(reenvelope 11 (Bytes.to_string p))
  in
  let plain = Msx.serialize (program_machine ~mapper:Msx.Scc_cart jr_self) in
  check "a format 12 state cut to format 11 restores" (Result.is_ok (forge plain ignore));
  let mode_at = String.length plain - header - after_v11 - v11_bytes in
  check "an SCC+ mode register without an SCC+ cart is refused"
    (Result.is_error (forge plain (fun p -> Bytes.set_int64_be p mode_at 0x20L)));
  (* the SCC block ends with 5 anchor bytes and 5 latched levels; channel
     1 is enabled, the others are not *)
  let level_at p ch = Bytes.length p - (8 * (5 - ch)) in
  check "the forging gives a state the build takes"
    (Result.is_ok (forge plain (fun p -> Bytes.set_int64_be p (level_at p 0) 100L)));
  check "an SCC anchor byte out of range is refused"
    (Result.is_error (forge plain (fun p -> Bytes.set_int64_be p (level_at p 0 - 8) 32L)));
  check "a latched level out of range is refused"
    (Result.is_error (forge plain (fun p -> Bytes.set_int64_be p (level_at p 0) 120L)));
  check "a disabled channel's latched level must be 0"
    (Result.is_error (forge plain (fun p -> Bytes.set_int64_be p (level_at p 1) 1L)));
  (* the cartridge mapper code: Snatcher's and SD Snatcher's states differ
     only there *)
  let snatcher = Msx.serialize (plus_cart Snatcher) in
  let code_at =
    let a = Msx.serialize (plus_cart Sd_snatcher) in
    let i = ref header in
    while a.[!i] = snatcher.[!i] do incr i done;
    !i - 7 - header
  in
  let recode code = forge snatcher (fun p -> Bytes.set_int64_be p code_at code) in
  check "the mapper code is where the forging writes" (Result.is_ok (recode 11L));
  check "an SCC+ RAM of another kind's size is refused" (Result.is_error (recode 12L));
  check "an empty SCC cart with bytes is refused" (Result.is_error (recode 9L));
  (* a stopped channel's latched level survives a restore *)
  let t = program_machine jr_self in
  for i = 0 to 31 do mw t (0x9800 + i) 0x7f done;
  mw t 0x9880 8;
  mw t 0x988a 15;
  for i = 0 to 31 do mw t (0x9800 + i) 0x80 done;
  let r = restored (Msx.serialize t) in
  Msx.start_audio t ~rate;
  Msx.start_audio r ~rate;
  Msx.step t ~frames:1;
  Msx.step r ~frames:1;
  let a = take t and b = take r in
  check "a restored stopped channel holds its latched level"
    ((int16s a).(100) = 1632 && Bytes.equal a b)

let () =
  chip_real ();
  chip_timing ();
  chip_reads ();
  chip_modes ();
  chip_state ();
  mix_weight ();
  mix_late_and_cadence ();
  cart_konami_scc ();
  cart_scc_plus ();
  machine_sound ();
  machine_rules ();
  machine_rules ~mapper:(Msx.Scc_plus Snatcher) ();
  chip_latch ();
  saves ();
  if !failures > 0 then exit 1;
  print_endline "scc_test: all pass"
