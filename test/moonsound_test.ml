(* The Moonsound's FM part as the machine sees it: status, busy, NEW2,
   the timers on the YMF278B's clock, the register banks; then in a
   machine: ports 0xC4-0xC7, the Z80's interrupt, the save state (format
   17) and the sound. Expected values follow openMSX 21.0
   src/sound/YMF278B.cc, YMF262.cc, EmuTimer.cc and
   share/extensions/moonsound.xml. *)

let failures = ref 0

let check name cond =
  if not cond then begin
    incr failures;
    Printf.eprintf "FAIL %s\n%!" name
  end

let wr ?(second = false) s ~at r v =
  Moonsound.write_address s ~at ~second r;
  Moonsound.write_data s ~at v

(* One timer count: 72 x 38 clocks of 33.8688 MHz in T-states, exactly
   13602271/47040. The k-th overflow of a timer of [count] started at 0
   is seen from this T-state on. *)
let overflow ~count k = ((k * count * 13602271) + 47040 - 1) / 47040

let chip () =
  let s = Moonsound.create () in
  check "power-on: status 0" (Moonsound.read_status s ~at:0 = 0);
  (* busy for 56 master clocks, 5.92 T-states, after a select or write *)
  Moonsound.write_address s ~at:100 ~second:false 0x20;
  check "busy 5 T-states after a select" (Moonsound.read_status s ~at:105 = 0x01);
  check "not 6 after" (Moonsound.read_status s ~at:106 = 0x00);
  Moonsound.write_data s ~at:200 0x21;
  check "busy after a write" (Moonsound.read_status s ~at:205 = 0x01 && Moonsound.read_status s ~at:206 = 0);
  check "the data port reads the register back" (Moonsound.read_data s = 0x21);
  (* the second bank: outside OPL3 mode its writes land in the first,
     except 105h *)
  wr ~second:true s ~at:300 0x40 0x3f;
  check "OPL2 mode: 140h lands in 040h"
    (Moonsound.register s 0x40 = 0x3f && Moonsound.register s 0x140 = 0 && Moonsound.read_data s = 0);
  wr ~second:true s ~at:400 0x05 0x01;
  check "105h is the second bank's even outside OPL3 mode"
    (Moonsound.register s 0x105 = 0x01 && Moonsound.register s 0x005 = 0);
  wr ~second:true s ~at:500 0x40 0x15;
  check "OPL3 mode: 140h is its own" (Moonsound.register s 0x140 = 0x15 && Moonsound.register s 0x40 = 0x3f);
  (* NEW2: bit 1 on the first status read after it is first set *)
  wr ~second:true s ~at:600 0x05 0x03;
  check "NEW2 set: bit 1 once" (Moonsound.read_status s ~at:700 = 0x02 && Moonsound.read_status s ~at:701 = 0);
  wr ~second:true s ~at:800 0x05 0x01;
  wr ~second:true s ~at:900 0x05 0x03;
  check "not again after a clear and a set" (Moonsound.read_status s ~at:1000 = 0)

let timers () =
  let s = Moonsound.create () in
  wr s ~at:0 0x02 0xff;
  wr s ~at:0 0x04 0x01;
  let first = overflow ~count:1 1 in
  check (Printf.sprintf "timer 1 at count 1 overflows at T-state %d (289.16 later)" first)
    (first = 290 && Moonsound.read_status s ~at:(first - 1) land 0x40 = 0
    && Moonsound.read_status s ~at:first = 0xc0);
  check "the IRQ line from the next overflow while the flag is clear, then at once"
    (Moonsound.irq_from s = 0);
  wr s ~at:first 0x04 0x80;
  check "R#4 bit 7 clears the flags; busy a moment"
    (Moonsound.read_status s ~at:first = 0x01 && Moonsound.read_status s ~at:(first + 6) = 0);
  check "the next overflow" (Moonsound.irq_from s = overflow ~count:1 2);
  wr s ~at:(first + 100) 0x04 0x01;
  check "R#4 again with the timer running keeps its grid" (Moonsound.irq_from s = overflow ~count:1 2);
  let s2 = Moonsound.create () in
  wr s2 ~at:0 0x02 0xff;
  wr s2 ~at:0 0x04 0x01;
  wr s2 ~at:1000 0x04 0x41;
  check "masking a set flag clears it" (Moonsound.read_status s2 ~at:1010 land 0xc0 = 0);
  (* a long run keeps to the YMF278B's clock: the 1000th overflow of a
     full count, 74025964.6 T-states on (289 a count would make it
     73984000) *)
  let s = Moonsound.create () in
  wr s ~at:0 0x02 0x00;
  wr s ~at:0 0x04 0x01;
  let k = overflow ~count:256 1000 in
  wr s ~at:(k - 1000) 0x04 0x80;
  check (Printf.sprintf "the 1000th overflow at %d, not a T-state off" k)
    (k = 74025965 && Moonsound.read_status s ~at:(k - 1) = 0 && Moonsound.read_status s ~at:k = 0xc0);
  (* a sync after a long gap (5.3 and 14.2 days of machine time) at count 1 *)
  List.iter
    (fun far ->
      let s = Moonsound.create () in
      wr s ~at:0 0x02 0xff;
      wr s ~at:0 0x04 0x01;
      wr s ~at:far 0x04 0x80;
      let k = (far * 47040 / 13602271) + 1 in
      let k = if overflow ~count:1 k <= far then k + 1 else k in
      check (Printf.sprintf "after a gap of %d T-states the next overflow is still on the grid" far)
        (Moonsound.irq_from s = overflow ~count:1 k))
    [ (3 lsl 39) + 12345; (1 lsl 42) + 777 ];
  (* timer 2: four times the count *)
  let s = Moonsound.create () in
  wr s ~at:10 0x03 0xff;
  wr s ~at:10 0x04 0x02;
  let t2 = 10 + overflow ~count:4 1 in
  check (Printf.sprintf "timer 2 at count 1: %d" t2)
    (Moonsound.read_status s ~at:(t2 - 1) = 0 && Moonsound.read_status s ~at:t2 = 0xa0);
  (* a masked flag is set, without the IRQ bit *)
  let s = Moonsound.create () in
  wr s ~at:0 0x02 0xff;
  wr s ~at:0 0x04 0x41;
  check "masked: the flag shows, no IRQ" (Moonsound.read_status s ~at:300 = 0x40 && Moonsound.irq_from s = max_int);
  wr s ~at:300 0x04 0x01;
  check "unmasked later: the IRQ bit comes with the flag" (Moonsound.read_status s ~at:310 = 0xc0);
  wr s ~at:300 0x04 0x00;
  check "a stopped timer leaves the flags" (Moonsound.read_status s ~at:2000 = 0xc0);
  wr s ~at:2000 0x04 0x80;
  check "and makes no more" (Moonsound.read_status s ~at:5000 = 0 && Moonsound.irq_from s = max_int)

(* --- in a machine *)

let machine () =
  Msx.create_with ~msx_music:false ~machine:{ Msx.ram_kb = 64; vram_kb = 128; roms = [ ""; ""; "" ] }

(* RAM (slot 3-2) in every page, the program at 0x0000 *)
let program_machine code =
  let t = machine () in
  Msx.port_out t 0xaa 0x50;
  Msx.port_out t 0xa8 0xff;
  Msx.mem_write t 0xffff 0xaa;
  List.iteri (fun i seg -> Msx.port_out t (0xfc + i) seg) [ 3; 2; 1; 0 ];
  List.iteri (fun i b -> Msx.mem_write t i b) code;
  t

let out port v = [ 0x3e; v; 0xd3; port ]
let reg r v = out 0xc4 r @ out 0xc5 v

(* Timer 1 at 0xF0 (16 counts, 4626.6 T-states); an ISR at 0x38 counts at
   0x8000 and clears the flags. *)
let timer_program ~r4 =
  let main = [ 0xf3; 0x31; 0x00; 0xf0; 0xed; 0x56 ] @ reg 0x02 0xf0 @ reg 0x04 r4 @ [ 0xfb; 0x18; 0xfe ] in
  let isr = [ 0x21; 0x00; 0x80; 0x34 ] @ reg 0x04 0x80 @ [ 0xfb; 0xed; 0x4d ] in
  main @ List.init (0x38 - List.length main) (fun _ -> 0) @ isr

let ports () =
  (* OUT (C),A puts B on the high address byte: 0xC6 with B = 1 still
     selects the second bank *)
  let t =
    program_machine
      [ 0x01; 0xc6; 0x01; 0x3e; 0x05; 0xed; 0x79; 0x0c; 0x3e; 0x01; 0xed; 0x79; 0x18; 0xfe ]
  in
  Msx.insert_moonsound t;
  Msx.step t ~frames:1;
  Msx.port_out t 0xc6 0x05;
  check "OUT (C) with B set reaches the second bank" (Msx.port_in t 0xc7 = 0x01);
  Msx.port_out t 0xc4 0x05;
  check "and not the first" (Msx.port_in t 0xc5 = 0x00);
  let t = machine () in
  check "no Moonsound: 0xC4-0xC7 read 0xFF" (List.for_all (fun p -> Msx.port_in t p = 0xff) [ 0xc4; 0xc5; 0xc6; 0xc7 ]);
  Msx.insert_moonsound t;
  check "inserted: the status reads 0" (Msx.port_in t 0xc4 land 0xfe = 0 && Msx.port_in t 0xc6 land 0xfe = 0);
  Msx.port_out t 0xc4 0xa3;
  Msx.port_out t 0xc5 0x77;
  check "0xC4/0xC5 reach the first bank" (Msx.port_in t 0xc5 = 0x77 && Msx.port_in t 0xc7 = 0x77);
  Msx.port_out t 0xc6 0x05;
  Msx.port_out t 0xc7 0x01;
  Msx.port_out t 0xc6 0xa3;
  Msx.port_out t 0xc7 0x55;
  Msx.port_out t 0xc4 0xa3;
  check "0xC6/0xC7 reach the second" (Msx.port_in t 0xc5 = 0x77);
  Msx.port_out t 0xc6 0xa3;
  check "and read it back" (Msx.port_in t 0xc7 = 0x55);
  Msx.insert_msx_audio t;
  check "an MSX-AUDIO beside it keeps 0xC0" (Msx.port_in t 0xc0 = 0x06 && Msx.port_in t 0xc7 = 0x55);
  Msx.eject_moonsound t;
  check "ejected: 0xFF again" (Msx.port_in t 0xc4 = 0xff && Msx.port_in t 0xc5 = 0xff && not (Msx.moonsound_inserted t));
  let count r4 frames =
    let t = program_machine (timer_program ~r4) in
    Msx.insert_moonsound t;
    Msx.mem_write t 0x8000 0;
    Msx.step t ~frames;
    (t, Msx.mem_read t 0x8000)
  in
  let _, n = count 0x01 1 in
  (* 59736 T-states a frame hold 12 periods of 4626.6 after the setup *)
  check (Printf.sprintf "an unmasked timer 1 interrupts the Z80 once a period (%d)" n) (n = 12);
  let _, n = count 0x41 1 in
  check (Printf.sprintf "a masked one does not (%d)" n) (n = 0);
  let t, _ = count 0x01 2 in
  let s = Msx.serialize t in
  match Msx.restore ~state:s with
  | Error e -> check ("restore: " ^ e) false
  | Ok r ->
    check "a state with a running timer round-trips" (Msx.serialize r = s);
    Msx.step t ~frames:3;
    Msx.step r ~frames:3;
    check "the restored machine interrupts as the original"
      (Msx.mem_read r 0x8000 = Msx.mem_read t 0x8000 && Msx.serialize r = Msx.serialize t)

(* The checks below forge formats 1-18, whose payload is one run of fields. *)
let payload = Save_formats.v18_payload
let wrap = Save_formats.wrap
let error state = match Msx.restore ~state with Ok _ -> "restored" | Error e -> e

(* The Moonsound block at the end of a state: 512 registers with their
   length, latch, status, mask, two NEW2 flags, busy time, two timers. *)
let block = 8 + 512 + (3 * 8) + 2 + 8 + (2 * (1 + 8 + 8))

(* the wave part after it (v18): latch, load time, registers, headers,
   address, no ROM, sample RAM *)
let wave_block = 8 + 8 + (8 + 256) + (8 + (24 * 7)) + 8 + 8 + (8 + 655360)

let save () =
  let t = machine () in
  let p = payload (Msx.serialize t) in
  check "format 16 restores with no Moonsound"
    (match Msx.restore ~state:(wrap ~version:16 (String.sub p 0 (String.length p - Save_formats.after 16))) with
     | Ok r -> not (Msx.moonsound_inserted r) && Msx.serialize r = Msx.serialize t
     | Error _ -> false);
  Msx.insert_moonsound t;
  Msx.port_out t 0xc4 0x04;
  Msx.port_out t 0xc5 0x40;
  let p = payload (Msx.serialize t) in
  let at = String.length p - wave_block - block in
  let forged off v =
    let b = Bytes.of_string p in
    Bytes.set_int64_be b (at + off) (Int64.of_int v);
    error (wrap ~version:State_codec.last_positional (Bytes.to_string b))
  in
  let latch = 8 + 512 and status = 8 + 512 + 8 and mask = 8 + 512 + 16 in
  check "the forging keeps a state the build takes" (forged mask 0x20 = "restored");
  check "a latch past 1FFh is refused" (forged latch 0x200 <> "restored");
  check "a mask with other bits is refused" (forged mask 0x10 = "invalid Moonsound status mask");
  check "an IRQ bit without an unmasked flag is refused"
    (forged status 0x80 = "Moonsound IRQ bit disagrees with its flags");
  check "a flag the mask lets through without the IRQ bit is refused"
    (forged status 0x20 = "Moonsound IRQ bit disagrees with its flags");
  let timer1_next = block - (2 * 17) + 1 in
  check "a timer overflow further ahead than a period is refused" (forged timer1_next max_int <> "restored");
  let busy = block - (2 * 17) - 8 in
  check "a busy time further ahead than a write is refused" (forged busy max_int <> "restored");
  check "a timer fraction of a whole T-state is refused" (forged (timer1_next + 8) 47040 <> "restored");
  let pending = busy - 2 in
  let b = Bytes.of_string p in
  Bytes.set_uint8 b (at + pending) 1;
  check "a pending NEW2 bit never signalled is refused"
    (error (wrap ~version:State_codec.last_positional (Bytes.to_string b)) = "invalid Moonsound NEW2 signal")

(* --- sound *)

let rate = Msx_audio.clock_hz  (* one sample a T-state: the mix as it is, unfiltered *)
let int16s b = Array.init (Bytes.length b / 2) (fun i -> Bytes.get_int16_le b (2 * i))
let take t = match Msx.take_audio t with Some b -> int16s b | None -> [||]
let peak a = Array.fold_left (fun m v -> max m (abs v)) 0 a

(* Channel 0's first operator alone, at full volume, to the outputs C0h
   bits 4-5 pick, in OPL3 mode *)
let voice t ~c0 =
  List.iter
    (fun (bank, r, v) ->
      Msx.port_out t (if bank = 1 then 0xc6 else 0xc4) r;
      Msx.port_out t (if bank = 1 then 0xc7 else 0xc5) v)
    [ (1, 0x05, 0x01); (0, 0x20, 0x21); (0, 0x40, 0x00); (0, 0x60, 0xf0); (0, 0x80, 0x0f); (0, 0xc0, c0);
      (0, 0xa0, 0x44) ]

let key t on =
  Msx.port_out t 0xc4 0xb0;
  Msx.port_out t 0xc5 (if on then 0x32 else 0x12)

let sound () =
  let play ~c0 =
    let t = program_machine [ 0x18; 0xfe ] in
    Msx.insert_moonsound t;
    Msx.start_audio t ~rate;
    voice t ~c0;
    key t true;
    Msx.step t ~frames:3;
    peak (take t)
  in
  (* a full channel swings 4084 on each side; their mean at 17/21 and
     -9 dB: 1240 *)
  let both = play ~c0:0x31 and a = play ~c0:0x11 in
  check (Printf.sprintf "a full-volume sine on A and B peaks at 1240 (%d)" both) (both >= 1238 && both <= 1240);
  check (Printf.sprintf "on A alone, half (%d)" a) (abs ((2 * a) - both) <= 2);
  check "on C and D alone, nothing" (play ~c0:0xc1 = 0);
  (* the chip runs on the YMF278B's clock: F-number 1023, block 7 is
     1023 x 2^7 / 2^20 x 33868800 / 684 = 6183.4 Hz (6208.4 at the
     Z80's 49716 Hz) *)
  let t = program_machine [ 0x18; 0xfe ] in
  Msx.insert_moonsound t;
  Msx.start_audio t ~rate;
  voice t ~c0:0x31;
  Msx.port_out t 0xc4 0xa0;
  Msx.port_out t 0xc5 0xff;
  Msx.port_out t 0xc4 0xb0;
  Msx.port_out t 0xc5 0x3f;
  ignore (take t);
  Msx.step t ~frames:60;
  let s = take t in
  let rises = ref 0 in
  for i = 1 to Array.length s - 1 do
    if s.(i - 1) < 0 && s.(i) >= 0 then incr rises
  done;
  let seconds = float_of_int (Array.length s) /. float_of_int rate in
  let hz = 1023. *. 128. /. 1048576. *. 33868800. /. 684. in
  let want = hz *. seconds in
  check (Printf.sprintf "%d cycles in %.4f s, %.0f at the YMF278B's clock" !rises seconds want)
    (Float.abs (float_of_int !rises -. want) <= 3.);
  (* a late start plays the same samples for a later note; the state
     does not depend on the sound *)
  let run start =
    let t = program_machine [ 0x18; 0xfe ] in
    Msx.insert_moonsound t;
    voice t ~c0:0x31;
    if start = 0 then Msx.start_audio t ~rate;
    Msx.step t ~frames:2;
    if start = 2 then Msx.start_audio t ~rate;
    Msx.step t ~frames:1;
    ignore (take t);
    key t true;
    Msx.step t ~frames:3;
    key t false;
    Msx.step t ~frames:2;
    (take t, Msx.serialize t)
  in
  let early, s0 = run 0 and late, s2 = run 2 and _, s3 = run 3 in
  check "a late start plays the same samples" (early = late && peak early > 1000);
  check "the state is the same with sound on, late or off" (s0 = s2 && s2 = s3);
  (* plugged while sound runs, then ejected *)
  let t = program_machine [ 0x18; 0xfe ] in
  Msx.start_audio t ~rate;
  Msx.insert_moonsound t;
  voice t ~c0:0x31;
  key t true;
  Msx.step t ~frames:2;
  check "plugged while sound runs: heard" (peak (take t) > 1000);
  Msx.eject_moonsound t;
  Msx.step t ~frames:1;
  let s = take t in
  check "ejected: silence" (peak (Array.sub s 1 (Array.length s - 1)) = 0);
  (* a restored machine plays its Moonsound once sound is on again *)
  let t = program_machine [ 0x18; 0xfe ] in
  Msx.insert_moonsound t;
  voice t ~c0:0x31;
  match Msx.restore ~state:(Msx.serialize t) with
  | Error e -> check ("restore: " ^ e) false
  | Ok r ->
    Msx.start_audio r ~rate;
    key r true;
    Msx.step r ~frames:2;
    check "restored, then sound on: heard" (peak (take r) > 1000)

let () =
  chip ();
  timers ();
  ports ();
  save ();
  sound ();
  if !failures > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failures;
    exit 1
  end
  else print_endline "moonsound_test: all pass"
