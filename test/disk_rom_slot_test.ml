(* The disk interface in slot 3-3, its own slot, as an NMS 8250 has it: the
   ROM (the stub or a real one) in page 1, the WD2793 window in every page.
   Slot 2 keeps its cartridge next to a disk game. States of format 12 and
   older keep the wiring their program saw. Ported from PR #135's design
   (real ROM in 3-3) and widened to the stub. *)

let failures = ref 0

let check name cond =
  if not cond then begin
    incr failures;
    Printf.eprintf "FAIL %s\n%!" name
  end

let rom_size = 0x4000
let rom_marker_at = 0x0100
let rom_marker = 0x5a

(* A 16KB real interface ROM with an "AB" header. *)
let real_rom_bytes =
  let b = Bytes.make rom_size '\xc9' in
  Bytes.blit_string "AB\x10\x40" 0 b 0 4;
  Bytes.set b rom_marker_at (Char.chr rom_marker);
  Bytes.to_string b

let disk_rom = match Msx.disk_rom_of_string real_rom_bytes with Ok rom -> rom | Error e -> failwith e

(* The stub as formats 1-12 put it in the cart buffer: "AB", INIT 0x4100,
   RETs. *)
let stub = "AB\x00\x41" ^ String.make (rom_size - 4) '\xc9'

let machine () = Msx.create ~machine:{ ram_kb = 64; vram_kb = 128; roms = [ ""; ""; "" ] }

(* A 32KB plain cart: page 1 and page 2 markers, and known bytes where the
   FDC window would sit (0x7FF8-0x7FFF). *)
let plain_cart =
  let b = Bytes.make 0x8000 '\000' in
  Bytes.blit_string "AB\x10\x41" 0 b 0 4;
  Bytes.set b 0x0100 '\xa5';
  Bytes.set b 0x4100 '\x3c';
  for k = 0 to 7 do Bytes.set b (0x3ff8 + k) (Char.chr (0x11 + k)) done;
  Bytes.to_string b

(* A 128KB Konami MegaROM: each 8KB segment starts with its own number. *)
let konami_cart = String.init 0x20000 (fun i -> if i land 0x1fff = 0 then Char.chr (i lsr 13) else '\000')

let sector_bytes = 512
let marker_sector = 5
let marker = 0x77
let result_addr = 0xc0f0

(* Boot sector: at +0x1E JP 0xC080, which loops (JR $). Sector 5 starts
   with the marker. *)
let idle_disk () =
  let b = Bytes.make (720 * 1024) '\000' in
  List.iteri (fun i v -> Bytes.set b (0x1e + i) (Char.chr v)) [ 0xc3; 0x80; 0xc0 ];
  List.iteri (fun i v -> Bytes.set b (0x80 + i) (Char.chr v)) [ 0x18; 0xfe ];
  Bytes.set b (marker_sector * sector_bytes) (Char.chr marker);
  Bytes.to_string b

(* Boot sector that reads sector 5 through H.PHYD (as Europa Sensen's
   does) and stores its first byte at 0xC0F0. *)

let buffer = 0xc100

let hphyd_disk () =
  let code =
    [ 0xd0;  (* RET NC *)
      0x21; buffer land 0xff; buffer lsr 8;  (* LD HL,buffer *)
      0x11; marker_sector; 0x00;  (* LD DE,sector *)
      0x01; 0xf9; 0x01;  (* LD BC,0x01F9 *)
      0xaf;  (* XOR A *)
      0xcd; 0xa7; 0xff;  (* CALL 0xFFA7 *)
      0x3a; buffer land 0xff; buffer lsr 8;  (* LD A,(buffer) *)
      0x32; result_addr land 0xff; result_addr lsr 8;  (* LD (result),A *)
      0x18; 0xfe ]
  in
  let b = Bytes.make (720 * 1024) '\000' in
  List.iteri (fun i v -> Bytes.set b (0x1e + i) (Char.chr v)) code;
  Bytes.set b (marker_sector * sector_bytes) (Char.chr marker);
  Bytes.to_string b

(* Once a booted idle disk loops at 0xC080, jump to [code] at 0xC040 and
   run a frame. *)
let run_from_c040 m code =
  Msx.step m ~frames:1;
  List.iteri (fun i b -> Msx.mem_write m (0xc040 + i) b) code;
  List.iteri (fun i b -> Msx.mem_write m (0xc080 + i) b) [ 0xc3; 0x40; 0xc0 ];
  Msx.step m ~frames:1

(* Read sector 5 by calling DSKIO (0x4010) in page 1 directly, and store
   its first byte at 0xC0F0: the marker when the traps serve the call. *)
let dskio_result m =
  Msx.mem_write m buffer 0;
  Msx.mem_write m result_addr 0;
  run_from_c040 m
    [ 0x21; buffer land 0xff; buffer lsr 8;  (* LD HL,buffer *)
      0x11; marker_sector; 0x00;  (* LD DE,sector *)
      0x01; 0xf9; 0x01;  (* LD BC,0x01F9 *)
      0xaf;  (* XOR A *)
      0xcd; 0x10; 0x40;  (* CALL 0x4010 *)
      0x3a; buffer land 0xff; buffer lsr 8;  (* LD A,(buffer) *)
      0x32; result_addr land 0xff; result_addr lsr 8;  (* LD (result),A *)
      0x18; 0xfe ];
  Msx.mem_read m result_addr

(* RST 30h (the BIOS's inter-slot call vector) to slot 3-2 0xC400. The
   traps serve it and 0xC400 stores 0x44; without them page 0's RAM runs
   and stores 0x33. *)
let rst30_result m =
  let result = 0xc311 in
  let store v = [ 0x3e; v; 0x32; result land 0xff; result lsr 8; 0x18; 0xfe ] in
  List.iteri (fun i b -> Msx.mem_write m (0x0030 + i) b) (store 0x33);
  List.iteri (fun i b -> Msx.mem_write m (0xc400 + i) b) (store 0x44);
  Msx.mem_write m result 0;
  run_from_c040 m [ 0xf7; 0x8b; 0x00; 0xc4; 0x18; 0xfe ];
  Msx.mem_read m result

(* Slot views: pages 1 and 2 on slot 2, or page 1 on slot 3-3. Page 3
   stays on slot 3 so 0xFFFF reaches the secondary slot register. *)
let view_slot2 t = Msx.port_out t 0xa8 0xe8

let view_slot33 t =
  Msx.port_out t 0xa8 0xcc;
  Msx.mem_write t 0xffff 0x0c

let side_reg = 0x7ffc

(* DRVTBL's slot byte, read with page 3 on the RAM (3-2) *)
let drvtbl_slot m =
  Msx.port_out m 0xa8 0xff;
  Msx.mem_write m 0xffff 0xaa;
  Msx.mem_read m 0xfb22
(* The checks below forge formats 1-18, whose payload is one run of fields. *)
let payload = Save_formats.v18_payload
let wrap version p = Save_formats.wrap ~version p

(* Format 13 appends the interface tag (8 bytes) and, per pending inter-slot
   return, a flag (1 byte while the return has no secondary slot to put
   back); [after_v13] is what later formats append after that
   (Save_formats). A format 12 state is the same machine without them, so
   an older build's bytes are these cut. *)
let after_v13 = Save_formats.after 13
let last_positional = State_codec.last_positional

let format_12_payload ?(pending = 0) s =
  let p = payload s in
  String.sub p 0 (String.length p - 8 - pending - after_v13)

let as_format_12 ?pending s = wrap 12 (format_12_payload ?pending s)

let restored state = match Msx.restore ~state with Ok t -> t | Error e -> failwith ("restore: " ^ e)
let restore_error state = match Msx.restore ~state with Ok _ -> "restored" | Error e -> e

let real_rom () =
  let t = machine () in
  Msx.load_cartridge t plain_cart;
  Msx.load_disk ~disk_rom t (idle_disk ());
  view_slot2 t;
  check "real ROM: slot 2 page 1 is the cart" (Msx.mem_read t 0x4100 = 0xa5);
  check "real ROM: slot 2 page 2 is the cart's second half" (Msx.mem_read t 0x8100 = 0x3c);
  check "real ROM: slot 2 shows cart bytes where the FDC window would be" (Msx.mem_read t 0x7ff8 = 0x11);
  view_slot33 t;
  check "real ROM: slot 3-3 page 1 is the interface ROM" (Msx.mem_read t (0x4000 + rom_marker_at) = rom_marker);
  Msx.mem_write t side_reg 1;
  check "real ROM: the FDC window lives in slot 3-3" (Msx.mem_read t side_reg = 1);
  view_slot2 t;
  Msx.mem_write t side_reg 0;
  view_slot33 t;
  check "real ROM: a slot 2 write does not reach the FDC" (Msx.mem_read t side_reg = 1);
  let s = Msx.serialize t in
  let r = restored s in
  check "real ROM: the round trip is stable" (Msx.serialize r = s);
  view_slot2 r;
  check "real ROM restored: slot 2 is the cart" (Msx.mem_read r 0x4100 = 0xa5);
  view_slot33 r;
  check "real ROM restored: 3-3 is the interface ROM" (Msx.mem_read r (0x4000 + rom_marker_at) = rom_marker);
  (* format 13's block ends with the ROM, its length and tag before it *)
  let p = Bytes.of_string (payload s) in
  let rom_end = Bytes.length p - after_v13 in
  let len_at = rom_end - rom_size - 8 in
  let tag_at = len_at - 8 in
  let forged f =
    let b = Bytes.copy p in
    f b;
    wrap last_positional (Bytes.to_string b)
  in
  check "the forging gives a state the build takes" (Result.is_ok (Msx.restore ~state:(forged ignore)));
  check "an unknown interface tag is refused"
    (restore_error (forged (fun b -> Bytes.set_int64_be b tag_at 9L)) = "invalid disk interface");
  let short = Bytes.cat (Bytes.sub p 0 (rom_end - 1)) (Bytes.sub p rom_end after_v13) in
  Bytes.set_int64_be short len_at (Int64.of_int (rom_size - 1));
  check "a saved ROM of another size is refused"
    (restore_error (wrap last_positional (Bytes.to_string short)) = "invalid disk interface ROM size");
  (* a MegaROM keeps its mapper next to the interface ROM *)
  let k = machine () in
  Msx.load_cartridge ~mapper:Msx.Konami k konami_cart;
  Msx.load_disk ~disk_rom k (idle_disk ());
  check "the cart keeps its mapper" (Msx.cart_mapper k = Msx.Konami);
  view_slot2 k;
  Msx.mem_write k 0x6000 5;
  check "slot 2 bank switching still works" (Msx.mem_read k 0x6000 = 5);
  view_slot33 k;
  check "slot 3-3 page 1 is still the interface ROM" (Msx.mem_read k (0x4000 + rom_marker_at) = rom_marker);
  (* no cart: the cartridge slot is an empty bus *)
  let e = machine () in
  Msx.load_disk ~disk_rom e (idle_disk ());
  Msx.port_out e 0xa8 0xea;
  check "empty slot 2 pages 0-2"
    (Msx.mem_read e 0x0000 = 0xff && Msx.mem_read e 0x4000 = 0xff && Msx.mem_read e 0x8000 = 0xff);
  check "no FDC window in empty slot 2" (Msx.mem_read e side_reg = 0xff);
  Msx.port_out e 0xa8 0xff;
  Msx.mem_write e 0xffff 0xff;
  check "the ROM shows in page 1 only"
    (Msx.mem_read e 0x0100 = 0xff && Msx.mem_read e 0x8100 = 0xff && Msx.mem_read e 0xc100 = 0xff);
  Msx.mem_write e 0x3ffc 1;
  check "the FDC window shows in page 0 of 3-3 too" (Msx.mem_read e 0x3ffc = 1);
  (* boot_disk leaves the real ROM and plants neither DRVTBL nor H.PHYD *)
  let before = drvtbl_slot e in
  (match Msx.boot_disk e with
   | Error err -> check ("boot_disk: " ^ err) false
   | Ok () ->
     check "boot_disk: page 1 on the real ROM in 3-3"
       (Msx.port_in e 0xa8 = 0xff && Msx.slot3_sel e = 0xae
        && Msx.mem_read e (0x4000 + rom_marker_at) = rom_marker);
     check "boot_disk: the real ROM writes DRVTBL itself" (Msx.mem_read e 0xfb22 = before))

(* The stub sits in 3-3, where C-BIOS's slot scan looks for "AB" headers
   (disk_test boots the C-BIOS ROMs through it), and slot 2 holds a sound
   cartridge or a game at the same time. *)
let stub_in_33 () =
  let t = machine () in
  Msx.load_cartridge ~mapper:Msx.Scc_cart t "";
  Msx.load_disk ~interface_rom:true t (idle_disk ());
  view_slot33 t;
  check "the stub's AB header and INIT in 3-3"
    (Msx.mem_read t 0x4000 = Char.code 'A' && Msx.mem_read t 0x4001 = Char.code 'B'
     && Msx.mem_read t 0x4002 = 0x00 && Msx.mem_read t 0x4003 = 0x41);
  Msx.mem_write t side_reg 1;
  check "the stub's FDC window in 3-3" (Msx.mem_read t side_reg = 1);
  view_slot2 t;
  Msx.mem_write t 0x9000 0x3f;
  Msx.mem_write t 0x9800 0x42;
  check "the SCC cart answers in slot 2 next to the disk" (Msx.mem_read t 0x9800 = 0x42);
  check "slot 2 page 1 is not the interface" (Msx.mem_read t 0x4000 <> Char.code 'A');
  let g = machine () in
  Msx.load_cartridge g plain_cart;
  Msx.load_disk ~interface_rom:true g (idle_disk ());
  view_slot2 g;
  check "a game cart next to the stub keeps the bytes under the FDC window"
    (Msx.mem_read g 0x7ff8 = 0x11 && Msx.mem_read g 0x7fff = 0x18);
  (* the warm-up replay mounts the stub in 3-3, not over the sound cart *)
  let w = machine () in
  Msx.load_cartridge ~mapper:(Msx.Scc_plus Scc_plus.Snatcher) w "";
  Msx.load_disk ~interface_rom:false w (hphyd_disk ());
  view_slot33 w;
  check "warm-up: no interface ROM shows" (Msx.mem_read w 0x4000 = 0xff);
  (match Msx.boot_disk w with
   | Error e -> check ("boot_disk: " ^ e) false
   | Ok () ->
     check "boot_disk: page 1 on 3-3, the rest on 3-2" (Msx.port_in w 0xa8 = 0xff && Msx.slot3_sel w = 0xae);
     check "boot_disk: the stub shows in page 1" (Msx.mem_read w 0x4000 = Char.code 'A');
     check "boot_disk: DRVTBL and H.PHYD name 3-3"
       (Msx.mem_read w 0xfb22 = 0x8f && Msx.mem_read w 0xffa8 = 0x8f);
     check "boot_disk: SLTTBL holds slot 3's secondary slot register" (Msx.mem_read w 0xfcc8 = 0xae);
     check "boot_disk: the SCC+ cart stays" (Msx.cart_mapper w = Msx.Scc_plus Scc_plus.Snatcher);
     Msx.step w ~frames:2;
     check "the sector read through H.PHYD and 3-3 arrives" (Msx.mem_read w result_addr = marker);
     check "after the call page 1 is back on 3-3" (Msx.port_in w 0xa8 = 0xff && Msx.slot3_sel w = 0xae))

(* An RST 30h call to an expanded slot changes the page's secondary slot
   and puts it back on return, also across a save and restore. *)
let inter_slot_return () =
  let t = machine () in
  Msx.load_disk ~interface_rom:false t (idle_disk ());
  (match Msx.boot_disk t with Ok () -> () | Error e -> failwith e);
  Msx.step t ~frames:1;
  (* page 1 must not alias page 3, where the test code runs *)
  Msx.port_out t 0xfd 2;
  (* the callee in 3-2 page 1: JR $ *)
  Msx.mem_write t 0xffff 0xaa;
  Msx.mem_write t 0x4200 0x18;
  Msx.mem_write t 0x4201 0xfe;
  Msx.mem_write t 0xffff 0xae;
  (* RST 30h to 0x8B (3-2) 0x4200, then store 0x5A at 0xC310 and loop *)
  List.iteri (fun i b -> Msx.mem_write t (0xc040 + i) b)
    [ 0xf7; 0x8b; 0x00; 0x42; 0x3e; 0x5a; 0x32; 0x10; 0xc3; 0x18; 0xfe ];
  Msx.mem_write t 0xc310 0;
  List.iteri (fun i b -> Msx.mem_write t (0xc080 + i) b) [ 0xc3; 0x40; 0xc0 ];
  Msx.step t ~frames:1;
  check "in the callee: page 1 on 3-2" (Msx.slot3_sel t = 0xaa && Msx.dump_pc t >= 0x4200 && Msx.dump_pc t <= 0x4201);
  let s = Msx.serialize t in
  let r = restored s in
  check "a pending return round-trips" (Msx.serialize r = s);
  List.iter
    (fun (name, m) ->
      Msx.mem_write m 0x4200 0xc9;  (* RET *)
      Msx.step m ~frames:1;
      check (name ^ ": the return puts 3-3 back in page 1")
        (Msx.slot3_sel m = 0xae && Msx.mem_read m 0xc310 = 0x5a))
    [ ("original", t); ("restored", r) ]

(* Formats 1-12 put the stub in the slot 2 buffer. A program saved then
   read slot 2 as the interface's slot; the machine stays wired so. *)
let legacy_stub () =
  let old = machine () in
  Msx.load_cartridge ~mapper:(Msx.Plain (Mirrored Header)) old stub;
  Msx.load_disk ~interface_rom:false old (hphyd_disk ());
  let r = restored (as_format_12 (Msx.serialize old)) in
  view_slot2 r;
  check "format 12: the stub still shows in slot 2" (Msx.mem_read r 0x4000 = Char.code 'A');
  Msx.mem_write r side_reg 1;
  view_slot33 r;
  check "format 12: and in 3-3, one FDC window in both"
    (Msx.mem_read r 0x4000 = Char.code 'A' && Msx.mem_read r side_reg = 1);
  let s = Msx.serialize r in
  check "format 12 restored: the current format keeps the wiring" (Msx.serialize (restored s) = s);
  (match Msx.boot_disk r with
   | Error e -> check ("boot_disk: " ^ e) false
   | Ok () ->
     check "format 12 restored: boot_disk names slot 2 as then"
       (Msx.mem_read r 0xfb22 = 0x02 && Msx.mem_read r 0xffa8 = 0x02 && Msx.port_in r 0xa8 = 0xfb
        && Msx.slot3_sel r = 0xaa);
     Msx.step r ~frames:2;
     check "format 12 restored: the traps serve DSKIO in slot 2" (Msx.mem_read r result_addr = marker));
  (* a format 12 state with a disk but no buffer (the warm-up) takes the
     new wiring *)
  let warm = machine () in
  Msx.load_disk ~interface_rom:false warm (hphyd_disk ());
  let r = restored (as_format_12 (Msx.serialize warm)) in
  check "format 12 warm-up: restores as a fresh machine" (Msx.serialize r = Msx.serialize warm)

(* A format 12 state saved in the middle of an inter-slot call into the
   slot 2 interface restores with its pending return and keeps running as
   the machine that saved it. *)
let legacy_mid_call () =
  (* the stub with a callee at 0x4200 that counts BC down from 0x1000 (about
     two frames) and returns *)
  let cart = Bytes.of_string stub in
  List.iteri (fun i b -> Bytes.set cart (0x200 + i) (Char.chr b))
    [ 0x01; 0x00; 0x10;  (* LD BC,0x1000 *)
      0x0b;  (* DEC BC *)
      0x78;  (* LD A,B *)
      0xb1;  (* OR C *)
      0x20; 0xfb;  (* JR NZ,-5 *)
      0xc9 ];
  let old = machine () in
  Msx.load_cartridge ~mapper:(Msx.Plain (Mirrored Header)) old (Bytes.to_string cart);
  Msx.load_disk ~interface_rom:false old (idle_disk ());
  let t = restored (as_format_12 (Msx.serialize old)) in
  (match Msx.boot_disk t with Ok () -> () | Error e -> failwith e);
  (* page 1 off the interface, RST 30h to slot 2 0x4200, then store 0x5A
     at 0xC310 and loop *)
  Msx.mem_write t 0xc310 0;
  run_from_c040 t
    [ 0x3e; 0xff; 0xd3; 0xa8;  (* LD A,0xFF; OUT (0xA8),A *)
      0xf7; 0x02; 0x00; 0x42;  (* RST 30h: slot 2, 0x4200 *)
      0x3e; 0x5a; 0x32; 0x10; 0xc3;  (* LD A,0x5A; LD (0xC310),A *)
      0x18; 0xfe ];
  check "format 12 mid-call: in the callee, page 1 on slot 2"
    (Msx.port_in t 0xa8 = 0xfb && Msx.dump_pc t >= 0x4200 && Msx.dump_pc t <= 0x4208);
  let s = Msx.serialize t in
  let r = restored (as_format_12 ~pending:1 s) in
  (* that format does not say what MEMPTR was *)
  let saved state =
    List.remove_assoc (State_section.name Z80_memptr) (Save_formats.sections state)
  in
  check "format 12 mid-call: restores as the machine that saved it"
    (saved (Msx.serialize r) = saved s);
  List.iter
    (fun (name, m) ->
      Msx.step m ~frames:3;
      check (name ^ ": the return puts page 1 back and the caller goes on")
        (Msx.port_in m 0xa8 = 0xff && Msx.mem_read m 0xc310 = 0x5a))
    [ ("format 12 mid-call original", t); ("format 12 mid-call restored", r) ];
  check "format 12 mid-call: both run the same" (Msx.serialize r = Msx.serialize t)

(* Formats 2-12 kept a real ROM in the cart buffer behind a flag, slot 2 an
   empty bus. It moves to 3-3, where it showed, and the traps stay off. *)
let legacy_real_rom () =
  let old = machine () in
  Msx.load_cartridge ~mapper:(Msx.Plain (Mirrored Header)) old real_rom_bytes;
  Msx.load_disk ~interface_rom:false old (idle_disk ());
  (* the flag follows ppi_a, ppi_c and the secondary slot register *)
  Msx.port_out old 0xa8 0xff;
  Msx.mem_write old 0xffff 0x9c;
  Msx.port_out old 0xa8 0xd7;
  Msx.port_out old 0xaa 0x5b;
  let p = Bytes.of_string (format_12_payload (Msx.serialize old)) in
  let anchor = Bytes.create 32 in
  List.iteri (fun i v -> Bytes.set_int64_be anchor (8 * i) (Int64.of_int v)) [ 0xd7; 0x5b; 0x9c; 0 ];
  let anchor = Bytes.to_string anchor in
  let s = Bytes.to_string p in
  let rec find i = if String.sub s i 32 = anchor then i else find (i + 1) in
  let flag_at = find 0 + 24 in
  Bytes.set_int64_be p flag_at 1L;
  let r = restored (wrap 12 (Bytes.to_string p)) in
  view_slot2 r;
  check "format 12 real ROM: slot 2 is an empty bus" (Msx.mem_read r 0x4000 = 0xff);
  view_slot33 r;
  check "format 12 real ROM: in 3-3" (Msx.mem_read r (0x4000 + rom_marker_at) = rom_marker);
  (* The traps stand back: a DSKIO call reaches the ROM's own code (RET)
     and RST 30h runs page 0's RAM. The stub's machine shows the traps
     serving both. *)
  let booted m = match Msx.boot_disk m with Ok () -> m | Error e -> failwith ("boot_disk: " ^ e) in
  let state = wrap 12 (Bytes.to_string p) in
  check "format 12 real ROM: DSKIO runs the ROM" (dskio_result (booted (restored state)) = 0);
  check "format 12 real ROM: RST 30h runs page 0" (rst30_result (booted (restored state)) = 0x33);
  let stub_machine () =
    let h = machine () in
    Msx.load_disk ~interface_rom:false h (idle_disk ());
    booted h
  in
  check "the stub in 3-3: the traps serve DSKIO" (dskio_result (stub_machine ()) = marker);
  check "the stub in 3-3: the traps serve RST 30h" (rst30_result (stub_machine ()) = 0x44);
  (* formats 13-18 keep 0 in the flag's place *)
  let now = Bytes.of_string (payload (Msx.serialize old)) in
  Bytes.set_int64_be now flag_at 1L;
  check "format 13 refuses the old flag"
    (restore_error (wrap last_positional (Bytes.to_string now)) = "invalid disk interface")

let () =
  real_rom ();
  stub_in_33 ();
  inter_slot_return ();
  legacy_stub ();
  legacy_mid_call ();
  legacy_real_rom ();
  if !failures > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failures;
    exit 1
  end
  else print_endline "disk_rom_slot_test: all pass"
