(* MSX-AUDIO's Y8950 as the machine sees it: status, timers, the IRQ line,
   the register file and the I/O pins, then the cartridge in a machine:
   ports 0xC0/0xC1, the Z80's interrupt, the save state and the sound.
   Expected values follow openMSX 21.0 src/sound/Y8950.cc, EmuTimer.cc,
   MSXAudio.cc, Y8950Periphery.cc and share/extensions/audio.xml. *)

let failures = ref 0

let check name cond =
  if not cond then begin
    incr failures;
    Printf.eprintf "FAIL %s\n%!" name
  end

let wr y ~at r v =
  Y8950.write_address y r;
  Y8950.write_data y ~at v

let status y ~at = Y8950.read_status y ~at

let rd y ~at r =
  Y8950.write_address y r;
  Y8950.read_data y ~at

(* bits 1 and 2 of the status always read 1 *)
let id = 0x06

let status_flags () =
  let y = Y8950.create () in
  check "reset: the buffer ready flag is set but no mask lets it show" (status y ~at:0 = id);
  check "reset: the IRQ line is high" (Y8950.irq_from y = max_int);
  check "reset: R#4 reads 0x18, R#19 0x0F as an output-less pin read"
    (rd y ~at:0 0x04 = 0x18 && Y8950.register y 0x19 = 0x0f);
  wr y ~at:10 0x04 0x60;
  check "R#4 0x60 unmasks the buffer ready flag: it shows and pulls the line"
    (status y ~at:10 = 0x80 lor 0x08 lor id && Y8950.irq_from y <= 10);
  wr y ~at:20 0x04 0x80;
  check "an IRQ reset clears the flags; an idle ADPCM unit sets buffer ready again"
    (status y ~at:20 = 0x80 lor 0x08 lor id);
  wr y ~at:30 0x04 0x78;
  check "every flag masked: nothing shows, the line is high"
    (status y ~at:30 = id && Y8950.irq_from y = max_int);
  check "R#4 without bit 7 reads back" (rd y ~at:30 0x04 = 0x78);
  wr y ~at:40 0x04 0x80;
  check "an IRQ reset leaves R#4 as it was" (rd y ~at:40 0x04 = 0x78)

let timers () =
  let y = Y8950.create () in
  (* timer 1 at 0xF0: 16 counts of 288 T-states *)
  wr y ~at:0 0x02 0xf0;
  wr y ~at:1000 0x04 0x39;
  let due = 1000 + (16 * 288) in
  check "timer 1: the line goes low at its first overflow" (Y8950.irq_from y = due);
  check "timer 1: not yet one T-state before" (status y ~at:(due - 1) = id);
  check "timer 1: the flag and IRQ at the overflow" (status y ~at:due = 0x80 lor 0x40 lor id);
  wr y ~at:(due + 5) 0x04 0x80;
  check "IRQ reset: flag and line clear" (status y ~at:(due + 5) = id);
  check "the next overflow is a period on" (Y8950.irq_from y = due + (16 * 288));
  (* a new value counts from the next overflow on *)
  wr y ~at:(due + 10) 0x02 0xfe;
  let second = due + (16 * 288) in
  check "a value written while running waits for the overflow" (Y8950.irq_from y = second);
  ignore (status y ~at:second);
  wr y ~at:(second + 1) 0x04 0x80;
  check "then it counts 2 x 288" (Y8950.irq_from y = second + 576);
  (* stopping it stops the overflows *)
  wr y ~at:(second + 2) 0x04 0x38;
  check "stopped: no IRQ to come" (Y8950.irq_from y = max_int);
  check "stopped: nothing set later" (status y ~at:(second + 100_000) = id);
  (* timer 2 at 0xFF: one count of 1152 T-states, masked *)
  let y = Y8950.create () in
  wr y ~at:0 0x03 0xff;
  wr y ~at:0 0x04 0x7a;
  check "a masked timer raises no IRQ" (Y8950.irq_from y = max_int);
  check "and its flag reads 0" (status y ~at:5000 = id);
  wr y ~at:5000 0x04 0x5a;
  check "unmasked later, the flag it set shows and pulls the line (openMSX)"
    (status y ~at:5000 = 0x80 lor 0x20 lor id && Y8950.irq_from y <= 5000);
  wr y ~at:5001 0x04 0x80;
  check "rewriting R#4 with the start bit held keeps the timer's grid"
    (Y8950.irq_from y = 5 * 1152);
  (* an R#4 write that keeps a flag masked clears it *)
  let y = Y8950.create () in
  wr y ~at:0 0x03 0xff;
  wr y ~at:0 0x04 0x7a;
  wr y ~at:2000 0x04 0x7a;
  wr y ~at:2001 0x04 0x5a;
  check "a flag cleared while masked does not show when unmasked" (status y ~at:2001 = id);
  check "the next overflow sets it again" (status y ~at:2304 = 0x80 lor 0x20 lor id);
  (* both timers; a long gap folds the overflows *)
  let y = Y8950.create () in
  wr y ~at:0 0x02 0x00;
  wr y ~at:0 0x03 0x00;
  wr y ~at:7 0x04 0x1b;
  check "both running: timer 1's 256 counts come first" (Y8950.irq_from y = 7 + (256 * 288));
  check "after both periods both flags are set"
    (status y ~at:(7 + (256 * 1152)) = 0x80 lor 0x60 lor id);
  wr y ~at:10_000_000 0x04 0x80;
  let next p = 7 + ((((10_000_000 - 7) / p) + 1) * p) in
  check "a long gap: each timer's next overflow stays on its own grid"
    (Y8950.irq_from y = min (next (256 * 288)) (next (256 * 1152)))

let registers () =
  let y = Y8950.create () in
  wr y ~at:0 0xa0 0x5a;
  wr y ~at:0 0xbd 0xc3;
  check "an FM register reads back" (rd y ~at:0 0xa0 = 0x5a && rd y ~at:0 0xbd = 0xc3);
  check "no music keyboard: R#5 reads 0xFF" (rd y ~at:0 0x05 = 0xff);
  check "the idle ADPCM unit: R#0F 0, R#13 and R#14 0, R#1A 0xFF"
    (rd y ~at:0 0x0f = 0 && rd y ~at:0 0x13 = 0 && rd y ~at:0 0x14 = 0 && rd y ~at:0 0x1a = 0xff);
  wr y ~at:0 0x16 0xff;
  wr y ~at:0 0x17 0xff;
  check "R#16 keeps bits 6-7, R#17 bits 0-2" (rd y ~at:0 0x16 = 0xc0 && rd y ~at:0 0x17 = 0x07);
  wr y ~at:0 0x18 0x00;
  check "every pin an input: pin 3 reads 1" (rd y ~at:0 0x19 = 0xf8);
  wr y ~at:0 0x18 0x0f;
  wr y ~at:0 0x19 0x05;
  check "every pin an output: they read what they drive" (rd y ~at:0 0x19 = 0xf5);
  let on = Y8950.output_enabled Music_module in
  check "the sound pin" (on 0x00 0x00 && on 0x08 0x08 && (not (on 0x08 0x00)) && on 0x07 0x00)

(* --- the cartridge in a machine *)

let machine () =
  Msx.create_with ~msx_music:false ~machine:{ Msx.ram_kb = 64; vram_kb = 128; roms = [ ""; ""; "" ] }

(* RAM (slot 3-2) in every page, the program at 0x0000, the key click
   low *)
let program_machine code =
  let t = machine () in
  Msx.port_out t 0xaa 0x50;
  Msx.port_out t 0xa8 0xff;
  Msx.mem_write t 0xffff 0xaa;
  List.iteri (fun i seg -> Msx.port_out t (0xfc + i) seg) [ 3; 2; 1; 0 ];
  List.iteri (fun i b -> Msx.mem_write t i b) code;
  t

let out port v = [ 0x3e; v; 0xd3; port ]  (* LD A,v; OUT (port),A *)
let reg r v = out 0xc0 r @ out 0xc1 v

(* Timer 1 at 0xF0 (16 x 288 T-states), unmasked or not; an ISR at 0x38
   counts at 0x8000 and resets the IRQ. *)
let timer_program ~r4 =
  let main =
    [ 0xf3; 0x31; 0x00; 0xf0; 0xed; 0x56 ]  (* DI; LD SP,0xF000; IM 1 *)
    @ reg 0x02 0xf0 @ reg 0x04 r4
    @ [ 0xfb; 0x18; 0xfe ]  (* EI; JR $ *)
  in
  let isr =
    [ 0x21; 0x00; 0x80; 0x34 ]  (* LD HL,0x8000; INC (HL) *)
    @ reg 0x04 0x80
    @ [ 0xfb; 0xed; 0x4d ]  (* EI; RETI *)
  in
  main @ List.init (0x38 - List.length main) (fun _ -> 0) @ isr

let in_machine () =
  let t = machine () in
  check "no MSX-AUDIO: port 0xC0 reads 0xFF" (Msx.port_in t 0xc0 = 0xff);
  check "not inserted" (not (Msx.msx_audio_inserted t));
  Msx.insert_msx_audio t;
  check "inserted: the status reads as a Y8950's" (Msx.port_in t 0xc0 = id);
  Msx.port_out t 0xc0 0xa3;
  Msx.port_out t 0xc1 0x77;
  check "ports 0xC0/0xC1 reach its registers" (Msx.port_in t 0xc1 = 0x77);
  Msx.eject_msx_audio t;
  check "ejected: 0xFF again" (Msx.port_in t 0xc0 = 0xff && Msx.port_in t 0xc1 = 0xff);
  (* the interrupt line *)
  let count r4 frames =
    let t = program_machine (timer_program ~r4) in
    Msx.insert_msx_audio t;
    Msx.mem_write t 0x8000 0;
    Msx.step t ~frames;
    (t, Msx.mem_read t 0x8000)
  in
  let _, n = count 0x39 1 in
  (* one frame of 59736 T-states holds 12 periods of 4608 after the setup *)
  check (Printf.sprintf "an unmasked timer 1 interrupts the Z80 once a period (%d)" n) (n = 12);
  let _, n = count 0x79 1 in
  check (Printf.sprintf "a masked timer 1 does not (%d)" n) (n = 0);
  (* saved with the timer running, a restored machine goes on the same way *)
  let t, _ = count 0x39 2 in
  let s = Msx.serialize t in
  match Msx.restore ~state:s with
  | Error e -> check ("restore: " ^ e) false
  | Ok r ->
    check "a state with MSX-AUDIO round-trips" (Msx.serialize r = s);
    check "restored: MSX-AUDIO inserted" (Msx.msx_audio_inserted r);
    Msx.step t ~frames:3;
    Msx.step r ~frames:3;
    check "restored: the timer goes on as in the original"
      (Msx.serialize r = Msx.serialize t && Msx.mem_read r 0x8000 = Msx.mem_read t 0x8000)

(* A state whose Y8950 block is changed: the status, the mask. Format 15
   puts the ADPCM unit after it: 18 integers, a flag and the 256KB memory
   with its length. *)
let adpcm_block = (18 * 8) + 1 + 8 + Y8950_adpcm.ram_size

(* After it, what later formats append (Save_formats): no Moonsound. *)
let after_adpcm = Save_formats.after 15

let restore_refusals () =
  let t = machine () in
  Msx.insert_msx_audio t;
  Msx.port_out t 0xc0 0x04;
  Msx.port_out t 0xc1 0x60;
  let s = Msx.serialize t in
  let header = String.length "OCAML-MSX\000" + 1 + 16 in
  let p = String.sub s header (String.length s - header) in
  let block_end = String.length p - after_adpcm - adpcm_block in
  let status_at = block_end - 32 and mask_at = block_end - 24 in
  let forged at v =
    let b = Bytes.of_string p in
    Bytes.set_int64_be b at (Int64.of_int v);
    let p = Bytes.to_string b in
    Printf.sprintf "OCAML-MSX\000%c" (Char.chr State_codec.format) ^ Digest.string p ^ p
  in
  let error state = match Msx.restore ~state with Ok _ -> "restored" | Error e -> e in
  check "the forging keeps a state the build takes" (error (forged status_at 0x88) = "restored");
  check "a flag the mask lets through without the IRQ bit is refused"
    (error (forged status_at 0x08) = "Y8950 IRQ bit disagrees with its flags");
  check "a status with bit 1 set is refused" (error (forged status_at 0x8a) = "invalid Y8950 status");
  check "a mask outside bits 3-6 is refused" (error (forged mask_at 0x07) = "invalid Y8950 status mask")

(* --- the sound *)

let rate = 44100
let int16s b = Array.init (Bytes.length b / 2) (fun i -> Bytes.get_int16_le b (2 * i))
let take t = match Msx.take_audio t with Some b -> int16s b | None -> [||]
let peak a = Array.fold_left (fun m v -> max m (abs v)) 0 a

(* A lone carrier at full volume on channel 0, sustained *)
let voice t =
  List.iter
    (fun (r, v) -> Msx.port_out t 0xc0 r; Msx.port_out t 0xc1 v)
    [ (0x20, 0x00); (0x40, 0x3f); (0x23, 0x21); (0x43, 0x00); (0x63, 0xf0); (0x83, 0x0f);
      (0xc0, 0x01); (0xa0, 0x44) ]

let key t on =
  Msx.port_out t 0xc0 0xb0;
  Msx.port_out t 0xc1 (if on then 0x32 else 0x12)

let sound () =
  let t = program_machine [ 0x18; 0xfe ] in
  Msx.insert_msx_audio t;
  Msx.start_audio t ~rate;
  voice t;
  key t true;
  Msx.step t ~frames:3;
  let p = peak (take t) in
  (* a full channel swings 4080..-4088 after the chip's DAC, at 36/63:
     -2336 *)
  check (Printf.sprintf "a full-volume sine peaks at 36/63 of 4088 (%d)" p) (p >= 2280 && p <= 2336);
  Msx.port_out t 0xc0 0x18;
  Msx.port_out t 0xc1 0x08;
  Msx.port_out t 0xc0 0x19;
  Msx.port_out t 0xc1 0x00;
  Msx.step t ~frames:1;
  let s = take t in
  check "I/O pin 3 driven low: silence" (peak (Array.sub s 1 (Array.length s - 1)) = 0);
  Msx.port_out t 0xc1 0x08;
  Msx.step t ~frames:1;
  check "driven high: the sound again" (peak (take t) > 2000);
  Msx.eject_msx_audio t;
  Msx.step t ~frames:1;
  let s = take t in
  check "ejected with sound on: silence" (peak (Array.sub s 1 (Array.length s - 1)) = 0);
  (* plugged with sound on, the chip joins the mix *)
  let t = program_machine [ 0x18; 0xfe ] in
  Msx.start_audio t ~rate;
  Msx.step t ~frames:1;
  Msx.insert_msx_audio t;
  voice t;
  key t true;
  Msx.step t ~frames:2;
  check "plugged with sound on, it sounds" (peak (take t) > 2000);
  (* started late, the samples for a note keyed after the start are those
     of a mix running from T-state 0 *)
  let run start_frame =
    let t = program_machine [ 0x18; 0xfe ] in
    Msx.insert_msx_audio t;
    voice t;
    Msx.step t ~frames:start_frame;
    Msx.start_audio t ~rate;
    Msx.step t ~frames:(4 - start_frame);
    ignore (take t);
    key t true;
    Msx.step t ~frames:3;
    key t false;
    Msx.step t ~frames:2;
    take t
  in
  let early = run 0 and late = run 3 in
  check "a late start plays the same samples for a later note" (early = late && peak early > 2000);
  (* ejecting one FM chip leaves the others playing: a wave that swings,
     not a level held *)
  let swings a = Array.fold_left max min_int a - Array.fold_left min max_int a > 1000 in
  let rom = Bytes.make 0x4000 '\xff' in
  let fmpac = match Fmpac.create rom with Ok f -> f | Error e -> failwith e in
  let t = program_machine [ 0x18; 0xfe ] in
  Msx.insert_msx_audio t;
  Msx.insert_fmpac t fmpac;
  Msx.start_audio t ~rate;
  voice t;
  key t true;
  Msx.step t ~frames:1;
  Msx.eject_slot1 t;
  ignore (take t);
  Msx.step t ~frames:2;
  check "the FM-PAC ejected: MSX-AUDIO plays on" (swings (take t));
  let t = Msx.create_with ~msx_music:true ~machine:{ Msx.ram_kb = 64; vram_kb = 128; roms = [ ""; ""; "" ] } in
  Msx.port_out t 0xaa 0x50;
  Msx.insert_msx_audio t;
  Msx.start_audio t ~rate;
  (* MSX-MUSIC: instrument 1 at full volume, F-number 0x15A, block 4, key on *)
  List.iter (fun (r, v) -> Msx.port_out t 0x7c r; Msx.port_out t 0x7d v)
    [ (0x30, 0x10); (0x10, 0x5a); (0x20, 0x19) ];
  Msx.step t ~frames:1;
  Msx.eject_msx_audio t;
  ignore (take t);
  Msx.step t ~frames:2;
  check "MSX-AUDIO ejected: MSX-MUSIC plays on" (swings (take t))

let () =
  status_flags ();
  timers ();
  registers ();
  in_machine ();
  restore_refusals ();
  sound ();
  if !failures > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failures;
    exit 1
  end
  else print_endline "y8950_test: all pass"
