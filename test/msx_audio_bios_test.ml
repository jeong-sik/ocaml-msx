(* The MSX-AUDIO BIOS cartridge (a Panasonic FS-CA1) with a stand-in ROM:
   its banks, RAM and registers, then in slot 1 of a machine: the ports
   the BIOS turns on, the cartridge's I/O pins, the sound, slot 1's other
   cartridges and the save state (format 16). *)

let failures = ref 0

let check name cond =
  if not cond then begin
    incr failures;
    Printf.eprintf "FAIL %s\n%!" name
  end

(* Byte [o] of bank [b] holds [b * 16 + o / 4096]: a bank and a 4KB block
   tell themselves apart. *)
let rom = Bytes.init Msx_audio_bios.rom_size (fun i -> Char.chr ((i / 0x8000 * 16) + (i mod 0x8000 / 0x1000)))

let bios () = match Msx_audio_bios.create rom with Ok b -> b | Error e -> failwith e

let cartridge () =
  check "a ROM of another size is refused"
    (Result.is_error (Msx_audio_bios.create (Bytes.make 0x8000 '\000')));
  let b = bios () in
  let rd = Msx_audio_bios.read b and wr = Msx_audio_bios.write b in
  check "bank 0 at power-on in 0x0000-0x7FFF, mirrored at 0x8000"
    (rd 0x0000 = 0x00 && rd 0x4000 = 0x04 && rd 0x8000 = 0x00 && rd 0x6000 = 0x06 && rd 0xE000 = 0x06);
  check "the RAM at 0x3000 of each 16KB reads 0xFF"
    (List.for_all (fun a -> rd a = 0xff) [ 0x3000; 0x7000; 0xB000; 0xF000; 0x3FFD ]);
  wr 0x7123 0x5A;
  check "a write lands in the RAM, seen in every page" (rd 0x3123 = 0x5A && rd 0xF123 = 0x5A);
  wr 0x2000 0x77;
  check "the ROM takes no write" (rd 0x2000 = 0x02);
  wr 0x7FFE 2;
  check "0x7FFE picks the bank; the RAM leaves" (rd 0x0000 = 0x20 && rd 0x4000 = 0x24 && rd 0x7123 = 0x27 && rd 0x3000 = 0x23);
  wr 0x3123 0x11;
  wr 0xFFFE 0;
  check "a write outside bank 0 misses the RAM; 0xFFFE mirrors 0x7FFE" (rd 0x3123 = 0x5A && rd 0x4000 = 0x04);
  check "the bank write also lands in the RAM under it" (rd 0x3FFE = 0x00);
  check "both port pairs off at power-on" (not (Msx_audio_bios.c0_ports b || Msx_audio_bios.c2_ports b));
  wr 0x7FFF 0x01;
  check "0x7FFF bit 0 turns on 0xC0/0xC1" (Msx_audio_bios.c0_ports b && not (Msx_audio_bios.c2_ports b));
  wr 0xFFFF 0x02;
  check "bit 1 0xC2/0xC3, through a mirror" (Msx_audio_bios.c2_ports b && not (Msx_audio_bios.c0_ports b))

(* RAM (slot 3-2) in pages 0, 2 and 3, slot 1 in page 1 *)
let machine () =
  let t = Msx.create_with ~msx_music:false ~machine:{ Msx.ram_kb = 64; vram_kb = 128; roms = [ ""; ""; "" ] } in
  Msx.port_out t 0xaa 0x50;
  Msx.port_out t 0xa8 0xf7;
  Msx.mem_write t 0xffff 0xaa;
  List.iteri (fun i seg -> Msx.port_out t (0xfc + i) seg) [ 3; 2; 1; 0 ];
  t

let reg ?(port = 0xc0) t r v =
  Msx.port_out t port r;
  Msx.port_out t (port + 1) v

let read_reg ?(port = 0xc0) t r =
  Msx.port_out t port r;
  Msx.port_in t (port + 1)

let rate = Msx_audio.clock_hz  (* one sample a T-state: the mix as it is, unfiltered *)
let int16s b = Array.init (Bytes.length b / 2) (fun i -> Bytes.get_int16_le b (2 * i))
let take t = match Msx.take_audio t with Some b -> int16s b | None -> [||]
let peak a = Array.fold_left (fun m v -> max m (abs v)) 0 a

(* 64 bytes of nibbles 7 and 9 in turns, played on repeat *)
let play t =
  List.iter (fun (r, v) -> reg t r v) [ (0x08, 0x00); (0x09, 0x00); (0x0A, 0x00); (0x0B, 0x0F); (0x0C, 0x00); (0x07, 0x60) ];
  for i = 0 to 63 do
    reg t 0x0F (if i / 4 mod 2 = 0 then 0x77 else 0x99)
  done;
  List.iter (fun (r, v) -> reg t r v) [ (0x07, 0x00); (0x10, 0x00); (0x11, 0x20); (0x12, 0xff); (0x07, 0xB0) ]

let in_machine () =
  let t = machine () in
  Msx.insert_msx_audio ~bios:(bios ()) t;
  check "slot 1 shows the BIOS" (Msx.mem_read t 0x4000 = 0x04 && Msx.mem_read t 0x5000 = 0x05);
  (* slot 1 in pages 0-2 for a moment *)
  Msx.port_out t 0xa8 0xd5;
  Msx.mem_write t 0x3123 0x66;
  check "in every page: the bank from 0x0000 and again from 0x8000, the RAM in each 16KB"
    (Msx.mem_read t 0x0000 = 0x00 && Msx.mem_read t 0x8000 = 0x00 && Msx.mem_read t 0x9000 = 0x01
    && Msx.mem_read t 0xB123 = 0x66 && Msx.mem_read t 0x7123 = 0x66);
  Msx.port_out t 0xa8 0xf7;
  check "the chip is plugged, its ports off" (Msx.msx_audio_inserted t && Msx.port_in t 0xc0 = 0xff);
  Msx.mem_write t 0x7FFF 0x01;
  check "0x7FFF turns on 0xC0: the status reads the chip" (Msx.port_in t 0xc0 land 0x06 = 0x06);
  check "0xC2 still off" (Msx.port_in t 0xc2 = 0xff);
  Msx.mem_write t 0x7FFF 0x03;
  reg ~port:0xc2 t 0x18 0x0A;
  check "0xC2/0xC3 reach the same chip" (read_reg t 0x18 = 0x0A && Msx.port_in t 0xc2 land 0x06 = 0x06);
  reg t 0x18 0x00;
  check "pins read as inputs give 0 on the FS-CA1" (read_reg t 0x19 = 0xf0);
  (* the sound: pin 3 low lets it out *)
  Msx.start_audio t ~rate;
  play t;
  Msx.step t ~frames:2;
  check "pins as inputs: the ADPCM unit sounds" (peak (take t) > 1000);
  reg t 0x18 0x08;
  reg t 0x19 0x08;
  Msx.step t ~frames:1;
  let s = take t in
  check "pin 3 driven high: silence" (peak (Array.sub s 1 (Array.length s - 1)) = 0);
  reg t 0x19 0x00;
  Msx.step t ~frames:1;
  check "driven low: sound again" (peak (take t) > 1000);
  (* the generic cartridge has pin 3 the other way round *)
  let g = machine () in
  Msx.insert_msx_audio g;
  check "without the BIOS, 0xC0 answers at once and pin 3 reads 1" (read_reg g 0x19 = 0xf8);
  (* slot 1 holds one cartridge *)
  Msx.eject_slot1 t;
  check "slot 1 ejected: the MSX-AUDIO is out" (not (Msx.msx_audio_inserted t) && Msx.port_in t 0xc0 = 0xff);
  Msx.insert_msx_audio ~bios:(bios ()) t;
  (match Fmpac.create (Bytes.make 0x4000 '\xff') with
   | Ok f -> Msx.insert_fmpac t f
   | Error e -> failwith e);
  check "an FM-PAC in slot 1 takes it out" (not (Msx.msx_audio_inserted t));
  Msx.insert_msx_audio ~bios:(bios ()) t;
  Msx.insert_msx_audio t;
  check "a ROM-less MSX-AUDIO in its place leaves slot 1 empty"
    (Msx.slot1 t = Msx.Empty_slot1 && Msx.port_in t 0xc0 land 0x06 = 0x06);
  Msx.insert_msx_audio ~bios:(bios ()) t;
  Msx.eject_msx_audio t;
  check "ejecting it empties slot 1" (Msx.slot1 t = Msx.Empty_slot1 && not (Msx.msx_audio_inserted t))

(* The sound follows a cartridge plugged while it runs, and a late start
   hears what an early one hears. *)
let sound () =
  let pin3_high t =
    reg t 0x18 0x08;
    reg t 0x19 0x08
  in
  let t = machine () in
  Msx.insert_msx_audio t;
  Msx.start_audio t ~rate;
  Msx.insert_msx_audio ~bios:(bios ()) t;
  Msx.mem_write t 0x7FFF 0x01;
  play t;
  pin3_high t;
  Msx.step t ~frames:2;
  let s = take t in
  check "plugged while sound runs: the FS-CA1's pin 3 high is silence" (peak (Array.sub s 1 (Array.length s - 1)) = 0);
  (* the same run with sound from the start, after the plug, or never *)
  let run start =
    let t = machine () in
    if start = 0 then Msx.start_audio t ~rate;
    Msx.insert_msx_audio ~bios:(bios ()) t;
    Msx.mem_write t 0x7FFF 0x01;
    play t;
    Msx.step t ~frames:1;
    if start = 1 then Msx.start_audio t ~rate;
    Msx.step t ~frames:1;
    ignore (take t);
    Msx.step t ~frames:2;
    (take t, Msx.serialize t)
  in
  let early, s0 = run 0 and late, s1 = run 1 and _, s2 = run 2 in
  check "a late start plays the same samples" (early = late && peak early > 1000);
  check "the state is the same with sound on, late or off" (s0 = s1 && s1 = s2)

(* The checks below forge formats 1-18, whose payload is one run of fields. *)
let payload = Save_formats.v18_payload
let wrap = Save_formats.wrap
let error state = match Msx.restore ~state with Ok _ -> "restored" | Error e -> e

(* The blocks at the end of a state with an MSX-AUDIO: the plugged flag,
   the Y8950 (256 registers with their length, latch, status, mask, two
   timers) and the ADPCM unit. *)
let y8950_block = 8 + 256 + (5 * 8)
let adpcm_block = (18 * 8) + 1 + 8 + Y8950_adpcm.ram_size

(* After it, what later formats append (Save_formats): no Moonsound. *)
let after_adpcm = Save_formats.after 15

let save () =
  let t = machine () in
  Msx.insert_msx_audio ~bios:(bios ()) t;
  Msx.mem_write t 0x7123 0x42;
  Msx.mem_write t 0x7FFF 0x01;
  reg t 0x20 0x21;
  Msx.step t ~frames:1;
  let s = Msx.serialize t in
  (match Msx.restore ~state:s with
   | Error e -> check ("restore: " ^ e) false
   | Ok r ->
     check "a state with the BIOS round-trips" (Msx.serialize r = s);
     check "restored: the BIOS in slot 1, its RAM, its ports, the FS-CA1's pins"
       (Msx.mem_read r 0x7123 = 0x42 && read_reg r 0x20 = 0x21 && read_reg r 0x19 = 0xf0
       && Msx.port_in r 0xc2 = 0xff));
  let p = payload s in
  check "format 15 had no BIOS to restore" (error (wrap ~version:15 p) = "invalid slot 1 cartridge");
  let no_chip =
    String.sub p 0 (String.length p - after_adpcm - adpcm_block - y8950_block - 1)
    ^ "\000" ^ String.sub p (String.length p - after_adpcm) after_adpcm
  in
  check "a BIOS without its chip is refused"
    (error (wrap ~version:State_codec.last_positional no_chip) = "MSX-AUDIO BIOS without its Y8950")

let () =
  cartridge ();
  in_machine ();
  sound ();
  save ();
  if !failures > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failures;
    exit 1
  end
  else print_endline "msx_audio_bios_test: all pass"
