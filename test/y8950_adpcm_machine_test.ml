(* MSX-AUDIO's ADPCM unit in a machine: its flags in the Y8950's status
   and on the Z80's interrupt line, its registers through ports
   0xC0/0xC1, the save state (format 15 and a format 14 one with an
   MSX-AUDIO), and the sound. *)

let failures = ref 0

let check name cond =
  if not cond then begin
    incr failures;
    Printf.eprintf "FAIL %s\n%!" name
  end

(* The ADPCM block format 15 appends: 18 integers, a flag and the 256KB
   memory with its length. *)
let adpcm_block = (18 * 8) + 1 + 8 + Y8950_adpcm.ram_size

(* After it, what later formats append (Save_formats): no Moonsound. *)
let after_adpcm = Save_formats.after 15

(* The checks below forge formats 1-18, whose payload is one run of fields. *)
let payload = Save_formats.v18_payload
let wrap = Save_formats.wrap

(* --- in a machine *)

let machine () =
  let t = Msx.create_with ~msx_music:false ~machine:{ Msx.ram_kb = 64; vram_kb = 128; roms = [ ""; ""; "" ] } in
  Msx.port_out t 0xaa 0x50;
  Msx.port_out t 0xa8 0xff;
  Msx.mem_write t 0xffff 0xaa;
  List.iteri (fun i seg -> Msx.port_out t (0xfc + i) seg) [ 3; 2; 1; 0 ];
  t

let reg t r v =
  Msx.port_out t 0xc0 r;
  Msx.port_out t 0xc1 v

(* The memory from 0 holds [bytes] bytes of nibbles 7 and 9 in turns of
   eight (a wave that climbs and falls); played at DELTA-N [delta]. *)
let fill t bytes =
  List.iter (fun (r, v) -> reg t r v)
    [ (0x08, 0x00); (0x09, 0x00); (0x0A, 0x00); (0x0B, (bytes / 4) - 1); (0x0C, 0x00); (0x07, 0x60) ];
  for i = 0 to bytes - 1 do
    reg t 0x0F (if i / 4 mod 2 = 0 then 0x77 else 0x99)
  done;
  reg t 0x07 0x00

let play ?(repeat = false) t ~delta =
  List.iter (fun (r, v) -> reg t r v) [ (0x10, delta land 0xff); (0x11, delta lsr 8); (0x12, 0xff) ];
  reg t 0x07 (if repeat then 0xB0 else 0xA0)

(* An ISR at 0x38 counts at 0x8000 and resets the IRQ *)
let isr_machine () =
  let t = machine () in
  let main = [ 0xf3; 0x31; 0x00; 0xf0; 0xed; 0x56; 0xfb; 0x18; 0xfe ] in
  let isr =
    [ 0x21; 0x00; 0x80; 0x34; 0x3e; 0x04; 0xd3; 0xc0; 0x3e; 0x80; 0xd3; 0xc1; 0xfb; 0xed; 0x4d ]
  in
  List.iteri (fun i b -> Msx.mem_write t i b) (main @ List.init (0x38 - List.length main) (fun _ -> 0) @ isr);
  Msx.mem_write t 0x8000 0;
  Msx.insert_msx_audio t;
  Msx.step t ~frames:1;
  t

let in_machine () =
  (* end of sample unmasked: one interrupt for one playthrough *)
  let t = isr_machine () in
  fill t 64;
  (* filling set end of sample: clear the flags before unmasking it *)
  reg t 0x04 0x80;
  reg t 0x04 0x68;
  play t ~delta:0x4000;
  (* 128 nibbles at 4 samples each: 512 samples, under one frame *)
  Msx.step t ~frames:2;
  check (Printf.sprintf "end of sample interrupts the Z80 once (%d)" (Msx.mem_read t 0x8000))
    (Msx.mem_read t 0x8000 = 1);
  check "ADPCM busy stays set after the end, as openMSX has it" (Msx.port_in t 0xc0 land 0x01 = 1);
  (* masked: none *)
  let t = isr_machine () in
  fill t 64;
  reg t 0x04 0x80;
  reg t 0x04 0x78;
  play t ~delta:0x4000;
  Msx.step t ~frames:2;
  check "masked, it does not" (Msx.mem_read t 0x8000 = 0);
  (* saved while it plays, a restored machine goes on the same way *)
  let t = machine () in
  Msx.insert_msx_audio t;
  fill t 256;
  play ~repeat:true t ~delta:0x1234;
  Msx.step t ~frames:1;
  (* a status read runs the unit up to now *)
  ignore (Msx.port_in t 0xc0);
  let s = Msx.serialize t in
  (match Msx.restore ~state:s with
   | Error e -> check ("restore: " ^ e) false
   | Ok r ->
     check "a state with the ADPCM unit playing round-trips" (Msx.serialize r = s);
     Msx.step t ~frames:2;
     Msx.step r ~frames:2;
     let output m = Msx.port_out m 0xc0 0x13; Msx.port_in m 0xc1 in
     let o = output t in
     check (Printf.sprintf "restored: it plays on as in the original (13h %02x)" o)
       (output r = o && o <> 0 && Msx.serialize r = Msx.serialize t));
  (* a forged ADPCM block: its address mask, its memory's size *)
  let p = payload s in
  let block = String.length p - after_adpcm - adpcm_block in
  let wrap = wrap ~version:State_codec.last_positional in
  let error state = match Msx.restore ~state with Ok _ -> "restored" | Error e -> e in
  let mask = Bytes.of_string p in
  Bytes.set_int64_be mask (block + (3 * 8)) 0x20000L;
  check "an address mask other than 16 or 18 bits is refused"
    (error (wrap (Bytes.to_string mask)) = "invalid ADPCM address mask");
  let len_at = block + (18 * 8) + 1 in
  let short =
    Bytes.cat (Bytes.sub (Bytes.of_string p) 0 (String.length p - after_adpcm - 1)) (Bytes.make after_adpcm '\000')
  in
  Bytes.set_int64_be short len_at (Int64.of_int (Y8950_adpcm.ram_size - 1));
  check "memory of another size is refused" (error (wrap (Bytes.to_string short)) = "invalid ADPCM memory size")

(* Buffer ready through the chip: status bit 3, and the interrupt while
   the unit plays the CPU's bytes. An ISR at 0x38 counts at 0x8000 and
   hands the unit its next byte, which clears the flag. *)
let feeder_machine () =
  let t = machine () in
  let main = [ 0xf3; 0x31; 0x00; 0xf0; 0xed; 0x56; 0xfb; 0x18; 0xfe ] in
  let isr =
    [ 0xf5; 0xe5; 0x21; 0x00; 0x80; 0x34 ]  (* PUSH AF; PUSH HL; LD HL,0x8000; INC (HL) *)
    @ [ 0x3e; 0x0f; 0xd3; 0xc0; 0x3e; 0x5a; 0xd3; 0xc1 ]  (* 0Fh <- 0x5A *)
    @ [ 0xe1; 0xf1; 0xfb; 0xed; 0x4d ]  (* POP HL; POP AF; EI; RETI *)
  in
  List.iteri (fun i b -> Msx.mem_write t i b) (main @ List.init (0x38 - List.length main) (fun _ -> 0) @ isr);
  Msx.mem_write t 0x8000 0;
  Msx.insert_msx_audio t;
  Msx.step t ~frames:1;
  t

let buffer_ready () =
  let t = machine () in
  Msx.insert_msx_audio t;
  reg t 0x04 0x70;
  reg t 0x07 0x60;
  reg t 0x0F 0x11;
  check "a byte written to memory shows buffer ready in the status" (Msx.port_in t 0xc0 land 0x08 <> 0);
  reg t 0x04 0x78;
  check "masked, the status reads it 0" (Msx.port_in t 0xc0 land 0x08 = 0);
  (* the CPU's bytes at DELTA-N 0x1000: a byte every 32 samples, 2304
     T-states, about 26 a frame of 59736 *)
  let t = feeder_machine () in
  List.iter (fun (r, v) -> reg t r v) [ (0x10, 0x00); (0x11, 0x10); (0x07, 0x80); (0x0F, 0x5A); (0x04, 0x70) ];
  Msx.step t ~frames:1;
  let n = Msx.mem_read t 0x8000 in
  check (Printf.sprintf "each byte the unit takes interrupts the Z80 once (%d)" n) (n >= 24 && n <= 27);
  (* end of sample from reading past stop pulls the line at once *)
  let t = isr_machine () in
  fill t 4;
  reg t 0x04 0x80;
  reg t 0x04 0x68;
  reg t 0x07 0x20;
  Msx.port_out t 0xc0 0x0F;
  let bytes = List.init 7 (fun _ -> Msx.port_in t 0xc1) in
  check "two dummy bytes, four bytes of memory, then 0" (List.nth bytes 2 = 0x77 && List.nth bytes 6 = 0);
  Msx.step t ~frames:1;
  check (Printf.sprintf "reading past stop interrupts the Z80 (%d)" (Msx.mem_read t 0x8000))
    (Msx.mem_read t 0x8000 = 1);
  (* the envelope (12h) reaches the machine's unit: 13h and 14h read its
     output *)
  let t = machine () in
  Msx.insert_msx_audio t;
  fill t 256;
  play ~repeat:true t ~delta:0x2000;
  let output () =
    Msx.port_out t 0xc0 0x13;
    let low = Msx.port_in t 0xc1 in
    Msx.port_out t 0xc0 0x14;
    (Msx.port_in t 0xc1 lsl 8) lor low
  in
  Msx.step t ~frames:1;
  let loud = output () in
  reg t 0x12 0x00;
  Msx.step t ~frames:1;
  let quiet = output () in
  check (Printf.sprintf "envelope 0 silences 13h and 14h (%04x, then %04x)" loud quiet) (loud <> 0 && quiet = 0)

(* A format 14 state with an MSX-AUDIO plugged: the Y8950 as saved, its
   ADPCM unit at reset. *)
let format_14 () =
  let t = machine () in
  Msx.insert_msx_audio t;
  List.iter (fun (r, v) -> reg t r v) [ (0x20, 0x21); (0xA0, 0x44); (0xB0, 0x32); (0x04, 0x68) ];
  Msx.step t ~frames:1;
  let p = payload (Msx.serialize t) in
  let y8950_end = String.length p - after_adpcm - adpcm_block in
  let v14 = wrap ~version:14 (String.sub p 0 y8950_end) in
  match Msx.restore ~state:v14 with
  | Error e -> check ("format 14 with an MSX-AUDIO: " ^ e) false
  | Ok r ->
    let q = payload (Msx.serialize r) in
    let w = State_codec.writer () in
    Y8950_adpcm.write_state w (Y8950_adpcm.create ());
    let fresh = Save_formats.payload (State_codec.finish w) in
    check "format 14 with an MSX-AUDIO: the Y8950 as saved"
      (String.sub q 0 y8950_end = String.sub p 0 y8950_end);
    check "and its ADPCM unit at reset" (String.sub q y8950_end (String.length q - y8950_end - after_adpcm) = fresh)

(* --- the sound *)

let rate = Msx_audio.clock_hz  (* one sample a T-state: the mix as it is, unfiltered *)
let int16s b = Array.init (Bytes.length b / 2) (fun i -> Bytes.get_int16_le b (2 * i))
let take t = match Msx.take_audio t with Some b -> int16s b | None -> [||]
let peak a = Array.fold_left (fun m v -> max m (abs v)) 0 a

let sound () =
  let t = machine () in
  Msx.insert_msx_audio t;
  fill t 256;
  Msx.start_audio t ~rate;
  play ~repeat:true t ~delta:0x2000;
  Msx.step t ~frames:3;
  let p = peak (take t) in
  (* a full-scale level at envelope 255 comes out at 2039, two Opl units
     each, at 36/63: 2330 *)
  check (Printf.sprintf "a full-scale sample peaks at 36/63 of 2 x 2039 (%d)" p) (p >= 2200 && p <= 2330);
  reg t 0x18 0x08;
  reg t 0x19 0x00;
  Msx.step t ~frames:1;
  let s = take t in
  check "I/O pin 3 driven low: silence" (peak (Array.sub s 1 (Array.length s - 1)) = 0);
  (* sound started while it plays: the samples from then on are those of
     a mix running from T-state 0, and the state is the same *)
  let run start_frame =
    let t = machine () in
    Msx.insert_msx_audio t;
    fill t 256;
    if start_frame = 0 then Msx.start_audio t ~rate;
    Msx.step t ~frames:1;
    play ~repeat:true t ~delta:0x1777;
    Msx.step t ~frames:1;
    if start_frame = 2 then Msx.start_audio t ~rate;
    Msx.step t ~frames:3;
    reg t 0x12 0x40;
    Msx.step t ~frames:1;
    (take t, Msx.serialize t)
  in
  let early, early_state = run 0 and late, late_state = run 2 in
  let tail = Array.sub early (Array.length early - Array.length late) (Array.length late) in
  check "a late start plays the same samples" (late = tail && peak late > 1000);
  check "the state does not depend on the sound" (early_state = late_state);
  let silent, silent_state = run 1 in
  check "nor on whether it is on" (silent = [||] && silent_state = early_state);
  (* the unit is not run when the sound starts: a sample that ended before
     leaves the same state *)
  let ended start =
    let t = machine () in
    Msx.insert_msx_audio t;
    fill t 16;
    play t ~delta:0x4000;
    Msx.step t ~frames:1;
    if start then Msx.start_audio t ~rate;
    Msx.step t ~frames:1;
    Msx.serialize t
  in
  check "starting the sound after a sample ended leaves the state as it is" (ended true = ended false)


let () =
  in_machine ();
  buffer_ready ();
  format_14 ();
  sound ();
  if !failures > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failures;
    exit 1
  end
  else print_endline "y8950_adpcm_machine_test: all pass"
