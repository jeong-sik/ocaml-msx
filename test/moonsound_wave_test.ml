(* The Moonsound's wave part: the YMF278B's registers, memory map and wave
   headers; its ports 0x7E/0x7F behind NEW2, the busy and load bits; the
   save state (format 18); and the sound of its slots. Expected values
   follow openMSX 21.0 src/sound/YMF278.cc, YMF278B.cc, MSXMoonSound.cc
   and share/extensions/moonsound.xml, except the memory map's copies of
   the 128 KB SRAM and mode 1, which follow the YMF278B's chip-select
   table (see ymf278.mli). *)

let failures = ref 0

let check name cond =
  if not cond then begin
    incr failures;
    Printf.eprintf "FAIL %s\n%!" name
  end

(* A stand-in ROM: byte i is i mod 251, so wave 0's header is bytes 0-11. *)
let rom =
  match Ymf278.rom_of_bytes (Bytes.init Ymf278.rom_size (fun i -> Char.chr (i mod 251))) with
  | Ok r -> r
  | Error e -> failwith e

let chip () =
  let c = Ymf278.create () in
  check "power-on: R#2 reads the device ID" (Ymf278.read c 0x02 = 0x20);
  check "power-on: F8h -9 dB, F9h 0 dB" (Ymf278.register c 0xf8 = 0x1b && Ymf278.register c 0xf9 = 0);
  check "power-on without a ROM: wave 0's header is open bus"
    (Ymf278.register c 0x80 = 0xff && Ymf278.register c 0xf7 = 0xff && Ymf278.sample_bits c 5 = 3
     && Ymf278.register c 0x08 = 0 && Ymf278.register c 0x68 = 0);
  let c = Ymf278.create ~rom () in
  check "power-on with the ROM: each slot loads wave 0's header"
    (Ymf278.register c 0x80 = 7 && Ymf278.register c 0x98 = 8 && Ymf278.register c (0xe0 + 23) = 11
     && Ymf278.sample_bits c 0 = 0 && Ymf278.sample_start c 0 = 0x000102 && Ymf278.sample_loop c 0 = 0x0304
     && Ymf278.sample_end c 0 = 0x0506);
  check "a ROM of another size is refused" (Result.is_error (Ymf278.rom_of_bytes (Bytes.create 0x100000)));
  (* memory through R#3-R#6 *)
  let at c a =
    Ymf278.write c 0x03 (a lsr 16);
    Ymf278.write c 0x04 ((a lsr 8) land 0xff);
    Ymf278.write c 0x05 (a land 0xff)
  in
  let put c a v = at c a; Ymf278.write c 0x06 v in
  let get c a = at c a; Ymf278.read c 0x06 in
  Ymf278.write c 0x02 0x01;
  put c 0x200000 0x11;
  put c 0x27ffff 0x12;
  put c 0x280000 0x21;
  put c 0x2bffff 0x22;
  put c 0x300000 0x31;
  put c 0x000010 0x41;
  check "mode 0: the 512 KB SRAM at 200000h" (get c 0x200000 = 0x11 && get c 0x27ffff = 0x12);
  check "mode 0: the 128 KB SRAM at 280000h, four times"
    (get c 0x280000 = 0x21 && get c 0x2a0000 = 0x21 && get c 0x2e0000 = 0x21 && get c 0x29ffff = 0x22);
  check "nothing at 300000h" (get c 0x300000 = 0xff);
  check "the ROM reads and takes no write" (get c 0x000010 = 0x10 && get c 0x1fffff = 0x1fffff mod 251);
  at c 0x3fffff;
  check "R#6 moves on one byte and wraps at 4 MB" (Ymf278.read c 0x06 = 0xff && Ymf278.address c = 0 && Ymf278.read c 0x06 = 0);
  Ymf278.write c 0x02 0x03;
  check "mode 1: the 512 KB SRAM's first 128 KB at 380000h, the 128 KB SRAM at 3A0000h"
    (get c 0x380000 = 0x11 && get c 0x3a0000 = 0x21 && get c 0x3bffff = 0x22 && get c 0x200000 = 0xff
     && get c 0x3c0000 = 0xff);
  Ymf278.write c 0x02 0x00;
  at c 0x200000;
  check "without access R#6 reads FFh and the address stays" (Ymf278.read c 0x06 = 0xff && Ymf278.address c = 0x200000);
  Ymf278.write c 0x06 0x77;
  Ymf278.write c 0x02 0x01;
  check "and a write is dropped" (Ymf278.address c = 0x200000 && get c 0x200000 = 0x11);
  Ymf278.write c 0x03 0xff;
  check "R#3 keeps 6 bits" (Ymf278.read c 0x03 = 0x3f);
  (* a wave from 384 takes its header from the table R#2 bits 2-4 name *)
  let header = [ 0xa0; 0x01; 0x00; 0x00; 0x32; 0xff; 0x9c; 0x51; 0x52; 0x53; 0x54; 0x55 ] in
  at c 0x200000;
  List.iter (Ymf278.write c 0x06) header;
  Ymf278.write c 0x02 (0x01 lor (4 lsl 2));
  Ymf278.write c (0x20 + 3) 0x01;
  Ymf278.write c (0x08 + 3) 0x80;
  check "wave 384 from the table at 4 x 512 KB: its sample and registers"
    (Ymf278.sample_bits c 3 = 2 && Ymf278.sample_start c 3 = 0x200100 && Ymf278.sample_loop c 3 = 0x0032
     && Ymf278.sample_end c 3 = 0xff9c
     && List.for_all (fun g -> Ymf278.read c (0x08 + (24 * g) + 3) = 0x51 + g - 5) [ 5; 6; 7; 8; 9 ]
     && Ymf278.register c (0x80 + 4) = 7);
  Ymf278.write c 0x02 0x01;
  Ymf278.write c (0x08 + 3) 0x80;
  check "with table bits 0, from 384 x 12 in the ROM"
    (Ymf278.register c (0x80 + 3) = ((384 * 12) + 7) mod 251)

(* --- in a machine *)

let machine () =
  Msx.create_with ~msx_music:false ~machine:{ Msx.ram_kb = 64; vram_kb = 128; roms = [ ""; ""; "" ] }

let program_machine code =
  let t = machine () in
  Msx.port_out t 0xaa 0x50;
  Msx.port_out t 0xa8 0xff;
  Msx.mem_write t 0xffff 0xaa;
  List.iteri (fun i seg -> Msx.port_out t (0xfc + i) seg) [ 3; 2; 1; 0 ];
  List.iteri (fun i b -> Msx.mem_write t i b) code;
  t

let new2 t =
  Msx.port_out t 0xc6 0x05;
  Msx.port_out t 0xc7 0x03

let ww t r v =
  Msx.port_out t 0x7e r;
  Msx.port_out t 0x7f v

let rd t r =
  Msx.port_out t 0x7e r;
  Msx.port_in t 0x7f

let address t a =
  ww t 3 (a lsr 16);
  ww t 4 ((a lsr 8) land 0xff);
  ww t 5 (a land 0xff)

let ports () =
  let t = machine () in
  check "no Moonsound: 0x7E and 0x7F read FFh" (Msx.port_in t 0x7e = 0xff && Msx.port_in t 0x7f = 0xff);
  Msx.insert_moonsound t;
  ww t 0xf9 0x3f;
  check "without NEW2 select and write are dropped, reads go on" (Msx.port_in t 0x7f = 0x00 && Msx.port_in t 0x7e = 0xff);
  new2 t;
  check "NEW2 set: the F9h write before it was dropped" (rd t 0xf9 = 0x00);
  ww t 0xf9 0x3f;
  check "with NEW2 a write reads back" (rd t 0xf9 = 0x3f && rd t 0x02 = 0x20);
  ww t 0x02 0x01;
  address t 0x200010;
  List.iter (ww t 6) [ 0xde; 0xad ];
  address t 0x200010;
  check "the sample RAM through R#6" (rd t 6 = 0xde && Msx.port_in t 0x7f = 0xad);
  (* OUT (C),A with B set still reaches 0x7F *)
  let t = program_machine [ 0x01; 0x7e; 0x05; 0x3e; 0xf9; 0xed; 0x79; 0x0c; 0x3e; 0x12; 0xed; 0x79; 0x18; 0xfe ] in
  Msx.insert_moonsound t;
  new2 t;
  Msx.step t ~frames:1;
  check "OUT (C) with B set reaches the wave ports" (rd t 0xf9 = 0x12);
  Msx.eject_moonsound t;
  check "ejected: FFh again" (Msx.port_in t 0x7f = 0xff)

let status () =
  let s = Moonsound.create () in
  Moonsound.wave_select s ~at:0 0xf9;
  Moonsound.wave_write s ~at:0 0x12;
  check "without NEW2 nothing is busy and nothing written"
    (Moonsound.read_status s ~at:0 = 0 && Ymf278.register (Moonsound.wave s) 0xf9 = 0);
  Moonsound.write_address s ~at:0 ~second:true 0x05;
  Moonsound.write_data s ~at:0 0x03;
  check "NEW2's own bit 1, once" (Moonsound.read_status s ~at:100 = 0x02 && Moonsound.read_status s ~at:100 = 0);
  (* 88 master clocks are 9.3 T-states *)
  Moonsound.wave_select s ~at:1000 0xf9;
  check "busy 9 T-states after a wave select, not 10"
    (Moonsound.read_status s ~at:1009 = 0x01 && Moonsound.read_status s ~at:1010 = 0);
  Moonsound.wave_write s ~at:2000 0x12;
  check "and after a wave write" (Moonsound.read_status s ~at:2009 = 0x01 && Moonsound.read_status s ~at:2010 = 0);
  Moonsound.wave_select s ~at:3000 0x05;
  Moonsound.wave_write s ~at:3100 0x00;
  check "28 clocks after a write to R#3-R#6: 3 T-states"
    (Moonsound.read_status s ~at:3102 = 0x01 && Moonsound.read_status s ~at:3103 = 0);
  ignore (Moonsound.wave_read s ~at:3200);
  check "38 after a read of them: 5" (Moonsound.read_status s ~at:3204 = 0x01 && Moonsound.read_status s ~at:3205 = 0);
  Moonsound.wave_select s ~at:4000 0x08;
  ignore (Moonsound.wave_read s ~at:4100);
  check "a read of another register keeps nothing busy" (Moonsound.read_status s ~at:4100 = 0);
  (* a wave load: 10000 clocks, 1056.9 T-states *)
  Moonsound.wave_write s ~at:5000 0x00;
  check "loading a wave shows bit 1 for 1057 T-states"
    (Moonsound.read_status s ~at:5010 = 0x02 && Moonsound.read_status s ~at:6056 = 0x02
     && Moonsound.read_status s ~at:6057 = 0);
  Moonsound.wave_select s ~at:7000 0x20;
  Moonsound.wave_write s ~at:7100 0x01;
  check "a write past 1Fh loads nothing" (Moonsound.read_status s ~at:7110 = 0)

(* --- save state *)

(* The checks below forge formats 1-18, whose payload is one run of fields. *)
let payload = Save_formats.v18_payload
let wrap = Save_formats.wrap
let error state = match Msx.restore ~state with Ok _ -> "restored" | Error e -> e
let ram_block = 8 + 655360

(* latch, load time, registers, headers, address, ROM, RAM *)
let wave_block ~rom = 8 + 8 + (8 + 256) + (8 + (24 * 7)) + 8 + 8 + (if rom then Ymf278.rom_size else 0) + ram_block

let save () =
  let t = machine () in
  Msx.insert_moonsound ~rom t;
  new2 t;
  ww t 0x02 0x01;
  address t 0x200000;
  List.iter (ww t 6) [ 1; 2; 3 ];
  ww t 0x09 0x05;
  (* an FM select last, so the busy time is one a format 17 state had *)
  Msx.port_out t 0xc4 0x00;
  let s = Msx.serialize t in
  (match Msx.restore ~state:s with
   | Error e -> check ("restore: " ^ e) false
   | Ok r ->
     check "the wave part round-trips, ROM and RAM included" (Msx.serialize r = s);
     address r 0x200001;
     check "restored: the RAM, the registers, the ROM"
       (rd r 6 = 2 && rd r 0x09 = 5 && rd r (0x80 + 1) = ((5 * 12) + 7) mod 251));
  let p = payload s in
  let cut = String.sub p 0 (String.length p - wave_block ~rom:true) in
  (match Msx.restore ~state:(wrap ~version:17 cut) with
   | Error e -> check ("format 17: " ^ e) false
   | Ok r ->
     check "format 17 restores its FM part and a wave part at power-on without the ROM"
       (Msx.moonsound_inserted r && rd r 0xf8 = 0x1b && rd r 0x09 = 0 && rd r 0x80 = 0xff));
  let at = String.length p - wave_block ~rom:true in
  let forged off v =
    let b = Bytes.of_string p in
    Bytes.set_int64_be b (at + off) (Int64.of_int v);
    error (wrap ~version:State_codec.last_positional (Bytes.to_string b))
  in
  check "the forging keeps a state the build takes" (forged 0 0x10 = "restored");
  check "a wave latch past FFh is refused" (forged 0 0x100 <> "restored");
  check "a load time further ahead than a load is refused" (forged 8 max_int <> "restored");
  let address_at = 16 + (8 + 256) + (8 + (24 * 7)) in
  check "an address past 4 MB is refused" (forged address_at 0x400000 <> "restored");
  let b = Bytes.of_string p in
  Bytes.set_uint8 b (at + 16 + 8 + 3) 0x40;
  check "R#3 with bit 6 is refused"
    (error (wrap ~version:State_codec.last_positional (Bytes.to_string b)) = "invalid Moonsound memory address register");
  check "a ROM of another size is refused" (forged (address_at + 8) 1 <> "restored")

(* --- sound *)

let rate = 44100
let int16s b = Array.init (Bytes.length b / 2) (fun i -> Bytes.get_int16_le b (2 * i))

(* Sound at one sample a T-state is the mix as it is, unfiltered. [take] gives
   the level in the middle of each of the wave part's samples, which last
   715909/8820 T-states, for a machine whose sound started at T-state 0. *)
let taken = ref 0
let listen t = taken := 0; Msx.start_audio t ~rate:Msx_audio.clock_hz
let take_all t = match Msx.take_audio t with Some b -> int16s b | None -> [||]

let take t =
  let s = take_all t in
  let from = !taken in
  taken := from + Array.length s;
  let middle k = (k * 715909 / 8820) + 40 in
  let first_from at =
    let rec go k = if middle k >= at then k else go (k + 1) in
    go (at * 8820 / 715909)
  in
  let first = first_from from in
  Array.init (first_from !taken - first) (fun i -> s.(middle (first + i) - from))
let peak a = Array.fold_left (fun m v -> max m (abs v)) 0 a
let slot = 5
let sample_at = 0x200100

(* A sample of [data] (bytes) in RAM at 200100h, as wave 384 from the
   table at 200000h, with [bits] (0 8-bit, 1 12-bit, 2 16-bit), a loop
   point and an end of [length] samples; AR 15, no decay, RR 15, RC 15
   so that no rate correction applies. *)
let load t ?(bits = 2) ?(loop = 0) ?(adsr = (0xf0, 0x00, 0xff)) ?(lfo = 0) ?(am = 0) ~length data =
  let ar_d1r, dl_d2r, rc_rr = adsr in
  let stop = 0x10000 - length in
  ww t 0x02 (0x01 lor (4 lsl 2));
  address t 0x200000;
  List.iter (ww t 6)
    [ (bits lsl 6) lor (sample_at lsr 16); (sample_at lsr 8) land 0xff; sample_at land 0xff; loop lsr 8; loop land 0xff;
      stop lsr 8; stop land 0xff; lfo; ar_d1r; dl_d2r; rc_rr; am ];
  address t sample_at;
  List.iter (ww t 6) data

(* Octave 1, F-number 0: one sample a sample, 44100 Hz. *)
let note ?(octave = 1) ?(reverb = false) ?(tl = 0x01) ?(key = 0x80) t =
  ww t (0x20 + slot) 0x01;
  ww t (0x38 + slot) (((octave land 0x0f) lsl 4) lor if reverb then 0x08 else 0);
  ww t (0x50 + slot) tl;
  ww t (0x08 + slot) 0x80;
  ww t (0x68 + slot) key

let words16 n v = List.concat (List.init n (fun _ -> [ (v lsr 8) land 0xff; v land 0xff ]))

(* A 16-bit sample 4000h at 0 dB: 16384 on each side, their mean at
   17/21 x 1/8 of a PSG unit: 16384 x 17 / 168 = 1657.9 *)
let full = 1658

let machine_with_sound () =
  let t = program_machine [ 0x18; 0xfe ] in
  Msx.insert_moonsound t;
  new2 t;
  listen t;
  t

let play ?(frames = 2) ?bits ?loop ?adsr ?lfo ?am ?octave ?reverb ?tl ?key ?(setup = fun _ -> ()) ~length data =
  let t = machine_with_sound () in
  setup t;
  load t ?bits ?loop ?adsr ?lfo ?am ~length data;
  note ?octave ?reverb ?tl ?key t;
  ignore (take t);
  Msx.step t ~frames;
  (t, take t)

let first_loud s =
  let rec go i = if i >= Array.length s || abs s.(i) > 0 then i else go (i + 1) in
  go 0

let near a b tol = abs (a - b) <= tol

let sound () =
  let _, s = play ~length:100 (words16 100 0x4000) in
  check (Printf.sprintf "a 16-bit 4000h at 0 dB: %d" (peak s)) (near (peak s) full 1);
  let _, s8 = play ~bits:0 ~length:100 (List.init 100 (fun i -> if i < 50 then 0x40 else 0xc0)) in
  let _, s12 = play ~bits:1 ~length:100 (List.concat (List.init 50 (fun _ -> [ 0x40; 0x00; 0x40 ]))) in
  check "8- and 12-bit samples of the same value alike, signed"
    (peak s8 = peak s && peak s12 = peak s && near (Array.fold_left min 0 s8) (-full) 1 && s8.(first_loud s8) > 0);
  (* 12-bit pairs: 40h 1Fh 20h is 40Fh then 201h, 40F0h and 2010h, each
     reached at octave -7 (256 output samples a sample) *)
  let _, s = play ~bits:1 ~octave:(-7) ~length:100 (List.concat (List.init 50 (fun _ -> [ 0x40; 0x1f; 0x20 ]))) in
  let s = Array.sub s (first_loud s + 2) 600 in
  let hi = Array.fold_left max 0 s and lo = Array.fold_left min max_int s in
  check (Printf.sprintf "12-bit nibbles: %d and %d" lo hi)
    (near hi (full * 0x40f0 / 0x4000) 2 && near lo (full * 0x2010 / 0x4000) 2);
  (* a square of 100 samples at one sample a sample: 441 Hz *)
  let _, s = play ~frames:60 ~length:100 (words16 50 0x4000 @ words16 50 0xc000) in
  let rises = ref 0 in
  for i = 1 to Array.length s - 1 do
    if s.(i - 1) < 0 && s.(i) >= 0 then incr rises
  done;
  let want = 441. *. float_of_int (Array.length s) /. float_of_int rate in
  check (Printf.sprintf "%d cycles, %.0f at 44100 samples a second" !rises want) (Float.abs (float_of_int !rises -. want) <= 2.);
  (* the loop: past the end the position jumps back to the loop point *)
  let _, s = play ~loop:50 ~length:100 (words16 50 0x4000 @ words16 50 0xc000) in
  let i = first_loud s in
  check "the first pass plays both halves"
    (near s.(i + 10) full 1 && near s.(i + 60) (-full) 1);
  check "then only the loop" (Array.for_all (fun v -> near v (-full) 1) (Array.sub s (i + 110) 300));
  (* the jump back is by the loop's length, once: a step of 4 samples
     (octave 3) over a loop of 2 lands past the end and runs on into what
     follows it, where a step of 2 stays in the loop *)
  let past_end octave = snd (play ~octave ~loop:8 ~length:10 (words16 10 0x4000 @ words16 100 0xc000)) in
  check "a step longer than the loop overshoots it" (Array.exists (fun v -> v < 0) (past_end 3));
  check "a step as long as the loop stays in it" (Array.for_all (fun v -> v >= 0) (past_end 2) && peak (past_end 2) = full);
  (* 12-bit odd samples from the third byte; octave -7 steps 1/256 sample
     a sample, read between two samples linearly *)
  let _, s = play ~bits:1 ~octave:(-7) ~frames:3 ~length:100 (List.concat (List.init 50 (fun _ -> [ 0x40; 0x00; 0xc0 ]))) in
  let hi = Array.fold_left max 0 s and lo = Array.fold_left min 0 s in
  let mid = Array.exists (fun v -> abs v < 8) s in
  let between = Array.fold_left (fun n v -> if abs v < full / 2 then n + 1 else n) 0 s in
  check (Printf.sprintf "12-bit even and odd samples, joined by lines: %d..%d, %d of %d in the middle half" lo hi between
           (Array.length s))
    (near hi full 7 && near lo (-full) 7 && mid && between * 10 > Array.length s * 4);
  (* pan, DO2, mix level *)
  let p key = peak (snd (play ~key ~length:100 (words16 100 0x4000))) in
  check "pan 7: the left off, half the mean" (near (p 0x87) (full / 2) 1);
  check "pan 8: both off; 9: the right off" (p 0x88 = 0 && near (p 0x89) (full / 2) 1);
  check "pan 3: the left 9 dB down (3/8)" (near (p 0x83) ((full + (full * 3 / 8)) / 2) 2);
  check "pan 12: the right 12 dB down (1/4)" (near (p 0x8c) ((full + (full / 4)) / 2) 2);
  check "DO2: silent" (p 0x90 = 0);
  let mixed ?key v = peak (snd (play ?key ~setup:(fun t -> ww t 0xf9 v) ~length:100 (words16 100 0x4000))) in
  check "F9h 3Fh: off" (mixed 0x3f = 0);
  check "F9h 12h: -6 dB both sides" (near (mixed 0x12) (full / 2) 1);
  check "F9h 08h: the right -3 dB (3/4)" (near (mixed 0x08) ((full + (full * 3 / 4)) / 2) 1);
  check "F9h 08h with the left off: the right alone at 3/4" (near (mixed ~key:0x87 0x08) (full * 3 / 8) 1);
  (* TL: 0.375 dB a step; 7Fh off *)
  check "TL 20h: 12 dB down, a quarter" (near (peak (snd (play ~tl:0x41 ~length:100 (words16 100 0x4000)))) (full / 4) 1);
  (* a louder TL comes one step every 13.5 samples: 32 steps in 432 *)
  let t, _ = play ~frames:0 ~tl:0x41 ~length:100 (words16 100 0x4000) in
  ww t (0x50 + slot) 0x00;
  Msx.step t ~frames:1;
  let s = take t in
  let i = first_loud s in
  let at = ref i in
  while !at < Array.length s && s.(!at) < full do incr at done;
  check (Printf.sprintf "TL 20h to 0: full after %d samples" (!at - i)) (!at - i >= 400 && !at - i <= 450);
  check "TL 7Fh: off" (peak (snd (play ~tl:0xff ~length:100 (words16 100 0x4000))) = 0);
  (* a TL written without bit 0 moves one step every 27 samples going
     down: 16 steps (6 dB) take 432 *)
  let t, s = play ~frames:1 ~length:100 (words16 100 0x4000) in
  check "before the fade: full" (near (peak s) full 1);
  ww t (0x50 + slot) (0x20 lsl 1);
  Msx.step t ~frames:2;
  let s = take t in
  (* the first step comes 0-26 samples after the write *)
  check (Printf.sprintf "15 steps or fewer after 405 samples, 17 or more after 459 (%d, %d)" s.(405) s.(459))
    (s.(405) > full / 2 && s.(459) < full / 2);
  check "it ends a quarter" (near s.(Array.length s - 1) (full / 4) 1);
  (* a decay at rate 48 (D1R 12, RC 15): half a step a sample, 6 dB in
     128 samples; RR 15 to silence in 160 *)
  let t, s = play ~frames:1 ~adsr:(0xfc, 0xf0, 0xff) ~length:100 (words16 100 0x4000) in
  let i = first_loud s in
  check (Printf.sprintf "D1R 12: half after 128 samples (%d)" s.(i + 128)) (near s.(i + 128) (full / 2) 8);
  ww t (0x68 + slot) 0x00;
  Msx.step t ~frames:1;
  check "RR 15: silent within 170 samples" (Array.for_all (fun v -> v = 0) (Array.sub (take t) 170 300));
  (* a wave load during the release starts the sample over without a
     key-on: a slow RR 1 keeps it heard *)
  let t, _ = play ~frames:1 ~adsr:(0xf0, 0x00, 0xf1) ~length:1000 (words16 500 0x4000 @ words16 500 0xc000) in
  ww t (0x68 + slot) 0x00;
  ww t (0x08 + slot) 0x80;
  Msx.step t ~frames:1;
  check "a wave load in the release plays the sample from its start"
    (Array.for_all (fun v -> v > full / 2) (Array.sub (take t) 2 400));
  (* the rate correction is held at 0: RC 0 at octave -7 leaves D1R 12 at
     48 *)
  let _, s = play ~frames:1 ~octave:(-7) ~adsr:(0xfc, 0xf0, 0x0f) ~length:100 (words16 100 0x4000) in
  let i = first_loud s in
  check (Printf.sprintf "RC 0 at octave -7: rate 48, half after 128 (%d)" s.(i + 128)) (near s.(i + 128) (full / 2) 8);
  (* an attack at AR 10 (rate 40): a step every 8 samples, each closing
     1/16 of the way to 0 dB: 33 steps to -6 dB, 66 to 0 dB *)
  let _, s = play ~frames:3 ~adsr:(0xa0, 0x00, 0xff) ~length:100 (words16 100 0x4000) in
  let i = first_loud s in
  check (Printf.sprintf "AR 10: quiet at first, half at 264 samples (%d), full from 528" s.(i + 264))
    (abs s.(i) < full / 4 && s.(i + 264) > 780 && s.(i + 264) < 900 && s.(i + 500) < full - 5 && near s.(i + 560) full 1);
  (* the rate correction: RC 0 at octave 1 adds 2 to D1R 12's 48, and
     F-number bit 9 one more *)
  let _, s = play ~frames:1 ~adsr:(0xfc, 0xf0, 0x0f) ~length:100 (words16 100 0x4000) in
  let i = first_loud s in
  check (Printf.sprintf "RC 0: rate 50, 3/4 of a step a sample, half after 85 (%d)" s.(i + 85)) (near s.(i + 85) (full / 2) 12);
  let t, _ = play ~frames:0 ~adsr:(0xfc, 0xf0, 0x0f) ~length:100 (words16 100 0x4000) in
  ww t (0x38 + slot) ((1 lsl 4) lor 0x04);
  Msx.step t ~frames:1;
  let s = take t in
  let i = first_loud s in
  check (Printf.sprintf "and F-number bit 9: rate 51, 7/8 of a step a sample, half after 73 (%d)" s.(i + 73))
    (near s.(i + 73) (full / 2) 12);
  (* AR 15 written during an attack holds the level where it got to *)
  let t, _ = play ~frames:1 ~adsr:(0x80, 0x00, 0xff) ~length:100 (words16 100 0x4000) in
  ww t (0x98 + slot) 0xf0;
  Msx.step t ~frames:2;
  let s = take t in
  let held = s.(2) in
  check (Printf.sprintf "AR 15 mid-attack: held at %d" held)
    (held > 0 && held < full / 2 && Array.for_all (fun v -> v = held) (Array.sub s 2 (Array.length s - 2)));
  (* DL 15 is 93 dB: the decay goes on to silence, which comes at -60 dB
     exactly (env 640, 1280 samples at rate 48) *)
  let _, s = play ~frames:3 ~adsr:(0xfc, 0xf0, 0xff) ~length:100 (words16 100 0x4000) in
  let i = first_loud s in
  check (Printf.sprintf "DL 15: still heard at -56 dB (%d), silent from -60 dB" s.(i + 1200))
    (s.(i + 1200) > 0 && Array.for_all (fun v -> v = 0) (Array.sub s (i + 1300) (Array.length s - i - 1300)));
  (* DL 3: the decay stops at 9 dB, where D2R 0 holds it *)
  let _, s = play ~frames:2 ~adsr:(0xfc, 0x30, 0xff) ~length:100 (words16 100 0x4000) in
  check "DL 3: held at -9 dB" (near s.(Array.length s - 1) (full * 3 / 8) 1);
  (* the first decay ends on a sample its rate may move on: a DL written
     below the level waits for D1R 1's next chance, up to 2048 samples
     away, before D2R 15 takes the note to silence in 160 *)
  let t, _ = play ~frames:1 ~adsr:(0xf1, 0xff, 0xff) ~length:100 (words16 100 0x4000) in
  ww t (0xb0 + slot) 0x0f;
  Msx.step t ~frames:5;
  let s = take t in
  let quiet = ref (Array.length s) in
  while !quiet > 0 && s.(!quiet - 1) = 0 do decr quiet done;
  check (Printf.sprintf "DL 0 written mid-decay: loud for %d samples, then silent" !quiet)
    (!quiet > 170 && !quiet < 2048 + 170 && near s.(!quiet - 170) full 120 && !quiet < Array.length s);
  (* damping: rate 48 down to -12 dB, then 63 (4 steps a sample) *)
  let _, s = play ~key:0xc0 ~frames:1 ~length:100 (words16 100 0x4000) in
  let i = first_loud s in
  check (Printf.sprintf "damp: half after 128 samples (%d), silent from 390" s.(i + 128))
    (near s.(i + 128) (full / 2) 8 && s.(i + 380) > 0 && Array.for_all (fun v -> v = 0) (Array.sub s (i + 390) 200));
  (* the pseudo-reverb: from -18 dB the fall slows to rate 20 *)
  let _, s = play ~reverb:true ~frames:1 ~adsr:(0xfc, 0xf0, 0xff) ~length:100 (words16 100 0x4000) in
  let i = first_loud s in
  check (Printf.sprintf "reverb: held near -18 dB 200 samples after reaching it (%d)" s.(i + 584))
    (s.(i + 584) >= 195 && s.(i + 584) <= 212);
  (* tremolo: AM 7 at LFO 7 dips by 127 steps, 11.9 dB, down and back up
     again as a triangle *)
  let _, s = play ~lfo:(7 lsl 3) ~am:7 ~frames:10 ~length:100 (words16 100 0x4000) in
  let lo = Array.fold_left min max_int (Array.sub s 100 (Array.length s - 100)) in
  let bottom = ref 100 in
  while s.(!bottom) <> lo do incr bottom done;
  check (Printf.sprintf "tremolo AM 7: from full down to 421 (%d), still deep 50 samples on (%d)" lo s.(!bottom + 50))
    (near lo 421 3 && peak s = full && s.(!bottom + 50) < full / 2);
  let _, s = play ~key:0xa0 ~lfo:(7 lsl 3) ~am:7 ~frames:10 ~length:100 (words16 100 0x4000) in
  check "no tremolo while 68h-7Fh bit 5 holds the LFO"
    (Array.for_all (fun v -> v = full) (Array.sub s (first_loud s + 2) (Array.length s - first_loud s - 2)));
  (* and the LFO stays at 0 meanwhile: clearing bit 5 after 3 frames
     sounds as clearing it right after a fresh reset *)
  let released ~reset =
    let t, _ = play ~key:0xa0 ~lfo:(7 lsl 3) ~am:7 ~frames:3 ~length:100 (words16 100 0x4000) in
    ignore (take t);
    if reset then ww t (0x68 + slot) 0xa0;
    ww t (0x68 + slot) 0x80;
    Msx.step t ~frames:6;
    take t
  in
  let a = released ~reset:false and b = released ~reset:true in
  check "the LFO held by bit 5 starts from 0 when let go" (a = b && peak a - Array.fold_left min max_int a > 500);
  (* vibrato: VIB 7 raises the pitch over the LFO's first half and lowers it
     over the second, by up to 60/1024; a 4410 Hz square counts the
     difference *)
  let t, _ = play ~frames:0 ~lfo:((7 lsl 3) lor 7) ~length:10 (words16 5 0x4000 @ words16 5 0xc000) in
  ww t (0x68 + slot) 0x20;
  ww t (0x68 + slot) 0x80;
  Msx.step t ~frames:9;
  let s = take t in
  let rises a n =
    let c = ref 0 in
    for i = a + 1 to a + n - 1 do
      if s.(i - 1) < 0 && s.(i) >= 0 then incr c
    done;
    !c
  in
  let up = rises 0 3121 and down = rises 3121 3121 in
  check (Printf.sprintf "vibrato: %d cycles over the LFO's first half, %d over its second" up down) (up > down + 12);
  (* key-on and a wave load restart the sample from its start and the
     envelope from 0 dB (AR 15); a frame of D1R 12 left it near -34 dB *)
  let restart how =
    let t, _ = play ~frames:1 ~adsr:(0xfc, 0xf0, 0xff) ~length:1000 (words16 500 0x4000 @ words16 500 0xc000) in
    how t;
    Msx.step t ~frames:1;
    Array.sub (take t) 2 100
  in
  check "a key-on after a key-off starts the sample and the envelope again"
    (Array.for_all (fun v -> v > full / 2) (restart (fun t -> ww t (0x68 + slot) 0x00; ww t (0x68 + slot) 0x80)));
  check "so does a wave load while keyed"
    (Array.for_all (fun v -> v > full / 2) (restart (fun t -> ww t (0x08 + slot) 0x80)));
  check "a key-on while keyed does not"
    (Array.exists (fun v -> v < 0) (restart (fun t -> ww t (0x68 + slot) 0x80)));
  (* octave -8 stops the sample *)
  let _, s = play ~octave:(-8) ~length:100 (words16 1 0x4000 @ words16 99 0xc000) in
  check "octave -8 holds the first sample" (Array.for_all (fun v -> v >= 0) s && near (peak s) full 1)

(* The FM part's mix level F8h *)
let fm_mix () =
  let fm t =
    List.iter
      (fun (bank, r, v) ->
        Msx.port_out t (if bank = 1 then 0xc6 else 0xc4) r;
        Msx.port_out t (if bank = 1 then 0xc7 else 0xc5) v)
      [ (1, 0x05, 0x03); (0, 0x20, 0x21); (0, 0x40, 0x00); (0, 0x60, 0xf0); (0, 0x80, 0x0f); (0, 0xc0, 0x31);
        (0, 0xa0, 0x44); (0, 0xb0, 0x32) ]
  in
  let level v =
    let t = program_machine [ 0x18; 0xfe ] in
    Msx.insert_moonsound t;
    listen t;
    fm t;
    Option.iter (ww t 0xf8) v;
    Msx.step t ~frames:2;
    peak (take t)
  in
  let reset = level None and loud = level (Some 0x00) and off = level (Some 0x3f) in
  check (Printf.sprintf "F8h 00h: the FM part at 0 dB, 16/6 of -9 dB (%d, %d)" loud reset)
    (near (loud * 6) (reset * 16) 16);
  check "F8h 3Fh: the FM part off" (off = 0)

(* The mix one output sample a T-state: the wave part's grid and the mix
   levels taking effect at the T-state of their write *)
let grid () =
  let fm = Bytes.make 512 '\000' in
  let a =
    Msx_audio.create ~rate:Msx_audio.clock_hz ~now:0 ~psg:(Array.make 16 0) ~click:false
      ~moonsound:{ Msx_audio.fm; wave = Ymf278.create () } ()
  in
  let w at r v = Msx_audio.moonsound_wave_write a ~at r v in
  List.iter (fun (r, v) -> w 0 r v)
    ([ (0x02, 0x01 lor (4 lsl 2)); (0x03, 0x20); (0x04, 0x00); (0x05, 0x00) ]
     @ List.map (fun v -> (0x06, v)) [ 0x80 lor 0x20; 0x01; 0x00; 0; 0; 0xff; 0x9c; 0; 0xf0; 0; 0xff; 0 ]
     @ [ (0x04, 0x01); (0x05, 0x00) ]
     @ List.map (fun v -> (0x06, v)) (words16 100 0x4000)
     @ [ (0x20, 0x01); (0x38, 0x10); (0x50, 0x01); (0x08, 0x80); (0x68, 0x80) ]);
  w 1000 0xf9 0x3f;
  Msx_audio.render a ~until:1200;
  let s = int16s (Msx_audio.take a) in
  (* sample k from T-state ceil (k x 715909 / 8820): sample 1, the first
     after the start, at 82 *)
  let first = first_loud s in
  check (Printf.sprintf "the wave part's first sample starts at T-state 82 (%d)" first) (first = 82);
  check "and holds at full" (Array.for_all (fun v -> v = full) (Array.sub s 82 918));
  check "F9h written at T-state 1000 silences it from 1000" (Array.for_all (fun v -> v = 0) (Array.sub s 1000 200));
  (* F8h: the FM part's level moves at its write too *)
  let a =
    Msx_audio.create ~rate:Msx_audio.clock_hz ~now:0 ~psg:(Array.make 16 0) ~click:false
      ~moonsound:{ Msx_audio.fm; wave = Ymf278.create () } ()
  in
  List.iter (fun (r, v) -> Msx_audio.moonsound_write a ~at:0 r v)
    [ (0x105, 0x03); (0x20, 0x21); (0x40, 0x00); (0x60, 0xf0); (0x80, 0x0f); (0xc0, 0x31); (0xa0, 0x44); (0xb0, 0x32) ];
  Msx_audio.moonsound_wave_write a ~at:5000 0xf8 0x3f;
  Msx_audio.render a ~until:5200;
  let s = int16s (Msx_audio.take a) in
  check "F8h written at T-state 5000 silences the FM part from 5000"
    (peak (Array.sub s 4000 1000) > 500 && Array.for_all (fun v -> v = 0) (Array.sub s 5000 200))

(* Late start, state, plug and eject, restore, memory written while sound
   runs *)
let observer () =
  let run start =
    let t = program_machine [ 0x18; 0xfe ] in
    Msx.insert_moonsound t;
    new2 t;
    if start = 0 then listen t;
    Msx.step t ~frames:1;
    load t ~adsr:(0x8c, 0x30, 0x46) ~length:100 (words16 50 0x4000 @ words16 50 0xc000);
    ww t (0x80 + slot) 0x3f;
    ww t (0xe0 + slot) 0x05;
    Msx.step t ~frames:1;
    if start = 2 then listen t;
    Msx.step t ~frames:1;
    ignore (take_all t);
    ww t (0x68 + slot) 0x20;
    note t;
    ww t (0x80 + slot) 0x3f;
    ww t (0xe0 + slot) 0x05;
    Msx.step t ~frames:3;
    ww t (0x68 + slot) 0x00;
    Msx.step t ~frames:2;
    (take_all t, Msx.serialize t)
  in
  let early, s0 = run 0 and late, s2 = run 2 and _, s3 = run 3 in
  check "a late start plays the same samples for a note keyed after its LFO reset" (early = late && peak early > 500);
  check "the state is the same with sound on, late or off" (s0 = s2 && s2 = s3);
  (* reads of R#6 move the address of the sound's copy too: reading 60
     bytes then writing gives the sound of writing from 60 on *)
  let rewrite ~read =
    let t = machine_with_sound () in
    load t ~length:100 (words16 100 0x4000);
    address t sample_at;
    if read then for _ = 1 to 60 do ignore (rd t 6) done else address t (sample_at + 60);
    List.iter (ww t 6) (words16 70 0x2000);
    note t;
    Msx.step t ~frames:2;
    take_all t
  in
  let a = rewrite ~read:true and b = rewrite ~read:false in
  check "R#6 reads keep the sound's copy in step" (a = b && peak a = full);
  (* a key held before a late start is silent until its wave is loaded
     again, then sounds as in a sound started earlier: from the end of the
     wave part's sample the load lands in, which differs *)
  let reload start =
    let t = program_machine [ 0x18; 0xfe ] in
    Msx.insert_moonsound t;
    new2 t;
    if start = 0 then listen t;
    load t ~length:100 (words16 50 0x4000 @ words16 50 0xc000);
    note t;
    Msx.step t ~frames:1;
    if start = 1 then listen t;
    Msx.step t ~frames:1;
    let before = peak (take_all t) in
    ww t (0x08 + slot) 0x80;
    Msx.step t ~frames:2;
    (before, take_all t)
  in
  let early_before, early = reload 0 and late_before, late = reload 1 in
  let after s = Array.sub s 82 (Array.length s - 82) in
  check "a key held before a late start: silent, then as early once its wave loads again"
    (early_before = full && late_before = 0 && after early = after late && peak late = full);
  (* plugged while sound runs, then ejected *)
  let t = program_machine [ 0x18; 0xfe ] in
  listen t;
  Msx.insert_moonsound t;
  new2 t;
  load t ~length:100 (words16 100 0x4000);
  note t;
  Msx.step t ~frames:2;
  check "plugged while sound runs: heard" (near (peak (take_all t)) full 1);
  Msx.eject_moonsound t;
  Msx.step t ~frames:1;
  let s = take_all t in
  check "ejected: silence" (peak (Array.sub s 1 (Array.length s - 1)) = 0);
  (* a restored machine plays a wave keyed after sound is on again *)
  let t = program_machine [ 0x18; 0xfe ] in
  Msx.insert_moonsound t;
  new2 t;
  load t ~length:100 (words16 100 0x4000);
  match Msx.restore ~state:(Msx.serialize t) with
  | Error e -> check ("restore: " ^ e) false
  | Ok r ->
    listen r;
    note r;
    Msx.step r ~frames:2;
    check "restored, then sound on: the sample RAM plays" (near (peak (take_all r)) full 1)

let () =
  chip ();
  ports ();
  status ();
  save ();
  sound ();
  fm_mix ();
  grid ();
  observer ();
  if !failures > 0 then begin
    Printf.eprintf "%d failure(s)\n" !failures;
    exit 1
  end
  else print_endline "moonsound_wave_test: all pass"
