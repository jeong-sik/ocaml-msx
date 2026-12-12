(* MSX-MUSIC in slot 3-1 and the key click (PPI port C bit 7). *)

let failures = ref 0

let check name cond =
  if not cond then begin
    incr failures;
    Printf.eprintf "FAIL %s\n%!" name
  end

let clock = 3579545
let int16s b = Array.init (Bytes.length b / 2) (fun i -> Bytes.get_int16_le b (2 * i))
let signature = "APRLOPLL"

(* A 16KB MSX-MUSIC ROM image: an "AB" header with no entry points, as
   C-BIOS's cbios_music.rom has, and the signature at 0x18. *)
let music_rom ?(size = 0x4000) () =
  let b = Bytes.make size '\000' in
  Bytes.blit_string "AB" 0 b 0 2;
  Bytes.blit_string signature 0 b 0x18 8;
  Bytes.to_string b

(* Every page on RAM (3-2) with [code] at 0, as msx_sound_test's machine.
   [drive] writes port C as a BIOS does first (0x50: key click low). *)
let ram_machine ?(msx_music = true) ?(music = "") ?(drive = true) code =
  let t =
    Msx.create_with ~msx_music
      ~machine:{ Msx.ram_kb = 64; vram_kb = 128; roms = [ ""; ""; ""; music ] }
  in
  if drive then Msx.port_out t 0xaa 0x50;
  Msx.port_out t 0xa8 0xff;
  Msx.mem_write t 0xffff 0xaa;
  List.iteri (fun i seg -> Msx.port_out t (0xfc + i) seg) [ 3; 2; 1; 0 ];
  List.iteri (fun i b -> Msx.mem_write t i b) code;
  t

(* 1. A search over every slot for the signature at 0x4018, switching page 1
   by port 0xA8 and the slot 3 register at 0xFFFF. Slot p-s is C = p + 4 s;
   the first match goes to 0x8000, 0xFF when none matches. Pages 0, 2 and 3
   stay on RAM (3-2). *)
let probe =
  [ 0x0e; 0x00;              (* 00 LD C,0 *)
    0x79;                    (* 02 loop: LD A,C *)
    0xe6; 0x03; 0x87; 0x87;  (* 03 AND 3; ADD A,A; ADD A,A *)
    0xf6; 0xf3; 0xd3; 0xa8;  (* 07 OR F3; OUT (A8),A *)
    0x79; 0xe6; 0x0c;        (* 0B LD A,C; AND 0C *)
    0xf6; 0xa2;              (* 0E OR A2 *)
    0x32; 0xff; 0xff;        (* 10 LD (FFFF),A *)
    0x21; 0x18; 0x40;        (* 13 LD HL,4018 *)
    0x11; 0x00; 0x01;        (* 16 LD DE,0100 *)
    0x06; 0x08;              (* 19 LD B,8 *)
    0x1a; 0xbe; 0x20; 0x07;  (* 1B cmp: LD A,(DE); CP (HL); JR NZ,next *)
    0x23; 0x13; 0x10; 0xf8;  (* 1F INC HL; INC DE; DJNZ cmp *)
    0x79; 0x18; 0x08;        (* 23 LD A,C; JR store *)
    0x0c; 0x79;              (* 26 next: INC C; LD A,C *)
    0xfe; 0x10; 0x20; 0xd6;  (* 28 CP 16; JR NZ,loop *)
    0x3e; 0xff;              (* 2C LD A,FF *)
    0x32; 0x00; 0x80;        (* 2E store: LD (8000),A *)
    0x18; 0xfe ]             (* 31 JR $ *)

let search ?msx_music ?music () =
  let t = ram_machine ?msx_music ?music probe in
  String.iteri (fun i c -> Msx.mem_write t (0x100 + i) (Char.code c)) signature;
  Msx.step t ~frames:1;
  Msx.mem_read t 0x8000

let slot_3_1 = 3 + (4 * 1)

let slot_search () =
  check "the search finds MSX-MUSIC in slot 3-1" (search ~music:(music_rom ()) () = slot_3_1);
  check "without its ROM no slot answers" (search () = 0xff);
  check "a machine without MSX-MUSIC has none" (search ~msx_music:false () = 0xff);
  let t = ram_machine ~music:(music_rom ~size:0x2000 ()) [] in
  Msx.port_out t 0xa8 (0xf3 lor (3 lsl 2));
  Msx.mem_write t 0xffff (0xa2 lor (1 lsl 2));
  check "an 8KB ROM repeats over the page"
    (Msx.mem_read t 0x4018 = Char.code 'A' && Msx.mem_read t 0x6018 = Char.code 'A'
     && Msx.mem_read t 0x6000 = Char.code 'A');
  Msx.mem_write t 0xffff 0xaa;
  Msx.mem_write t 0x4018 0x5a;
  Msx.mem_write t 0xffff (0xa2 lor (1 lsl 2));
  Msx.mem_write t 0x4018 0;
  check "the ROM does not take writes" (Msx.mem_read t 0x4018 = Char.code 'A');
  Msx.mem_write t 0xffff 0xaa;
  Msx.port_out t 0xa8 0xff;
  check "nor do they reach the RAM in 3-2" (Msx.mem_read t 0x4018 = 0x5a);
  check "slot 3-2 is RAM on every page"
    (List.for_all
       (fun a -> Msx.mem_write t a (a lsr 8); Msx.mem_read t a = a lsr 8)
       [ 0x0400; 0x4400; 0x8400; 0xc400 ]);
  let refused f = match f () with _ -> false | exception Invalid_argument _ -> true in
  let make ~msx_music music () =
    Msx.create_with ~msx_music ~machine:{ Msx.ram_kb = 64; vram_kb = 128; roms = [ ""; ""; ""; music ] }
  in
  check "a ROM that is no power of two is refused" (refused (make ~msx_music:true (String.make 0x3000 'x')));
  check "a ROM over 16KB is refused" (refused (make ~msx_music:true (String.make 0x8000 'x')));
  check "a ROM without MSX-MUSIC is refused" (refused (make ~msx_music:false (music_rom ())));
  check "create builds MSX-MUSIC in" (Msx.msx_music (Msx.create ~machine:{ Msx.ram_kb = 64; vram_kb = 128; roms = [] }))

(* 2. Ports 0x7C/0x7D reach a YM2413 only with MSX-MUSIC. *)
let opll t r v = Msx.port_out t 0x7c r; Msx.port_out t 0x7d v

let fm_sound ~msx_music =
  let t = ram_machine ~msx_music [ 0x18; 0xfe ] in
  Msx.start_audio t ~rate:49716;
  List.iteri (opll t) [ 0x01; 0x21; 0x3f; 0x00; 0xf0; 0xf0; 0x00; 0x0f ];
  opll t 0x10 0x5a;
  opll t 0x30 0x00;
  opll t 0x20 0x19;
  Msx.step t ~frames:10;
  let s = match Msx.take_audio t with Some b -> int16s b | None -> [||] in
  (Array.exists (( <> ) 0) s, Msx.serialize t)

let ports () =
  let t = ram_machine [] in
  check "ports 0x7C/0x7D are write only" (Msx.port_in t 0x7c = 0xff && Msx.port_in t 0x7d = 0xff);
  let on, _ = fm_sound ~msx_music:true and off, state = fm_sound ~msx_music:false in
  check "with MSX-MUSIC the YM2413 sounds" on;
  check "without it the ports reach nothing" (not off);
  let silent = ram_machine ~msx_music:false [ 0x18; 0xfe ] in
  Msx.step silent ~frames:10;
  check "and the machine state is as if they were never written" (Msx.serialize silent = state)

(* 3. Save states: v10 keeps MSX-MUSIC and its ROM; v9 restores with it
   built in and no ROM. *)
let header = String.length "OCAML-MSX\000" + 1 + 16

let reenvelope version payload =
  "OCAML-MSX\000" ^ String.make 1 (Char.chr version) ^ Digest.string payload ^ payload

(* What later formats append after the v10 fields: format 11's SCC+ mode
   register and SCC, format 12's slot 1 tag, format 13's disk interface
   tag, format 14's MSX-AUDIO flag (see state_test). A format 10
   state ends before them. *)
let after_v10 = 8 + (8 * ((5 * 32) + (5 * 3) + 3 + (5 * 3))) + 8 + 8 + 1

let as_format_10 state =
  let p = String.sub state header (String.length state - header - after_v10) in
  reenvelope 10 p

let saves () =
  let restored state = match Msx.restore ~state with Ok t -> t | Error e -> failwith e in
  let rom = music_rom () in
  let t = ram_machine ~music:rom probe in
  String.iteri (fun i c -> Msx.mem_write t (0x100 + i) (Char.code c)) signature;
  let state = Msx.serialize t in
  let r = restored state in
  check "a state keeps MSX-MUSIC and its ROM" (Msx.msx_music r && Msx.serialize r = state);
  check "a format 10 state too" (Msx.serialize (restored (as_format_10 state)) = state);
  Msx.step r ~frames:1;
  check "and the restored machine finds it" (Msx.mem_read r 0x8000 = slot_3_1);
  let off = ram_machine ~msx_music:false [] in
  let state = Msx.serialize off in
  check "a machine without MSX-MUSIC restores without it"
    (not (Msx.msx_music (restored state)) && Msx.serialize (restored state) = state);
  (* v9 is the v10 payload without its last 1 + 8 bytes (no ROM) *)
  let plain = ram_machine [] in
  let current = Msx.serialize plain in
  let payload = String.sub current header (String.length current - header - after_v10) in
  let v9 = reenvelope 9 (String.sub payload 0 (String.length payload - 9)) in
  let r9 = restored v9 in
  check "a format 9 state restores with MSX-MUSIC and no ROM"
    (Msx.msx_music r9 && Msx.serialize r9 = current);
  let v10_payload = String.sub state header (String.length state - header - after_v10) in
  let forge f =
    let p = Bytes.of_string v10_payload in
    f p;
    Msx.restore ~state:(reenvelope 10 (Bytes.to_string p))
  in
  let ym_at = String.length v10_payload - 9 - (8 * 64) in
  check "a state that wrote the YM2413 without MSX-MUSIC is refused"
    (Result.is_error (forge (fun p -> Bytes.set_int64_be p ym_at 1L)));
  check "so is one that set its address latch"
    (Result.is_error (forge (fun p -> Bytes.set_int64_be p (ym_at - 8) 1L)));
  let with_rom ~msx_music size =
    let p = String.sub v10_payload 0 (String.length v10_payload - 9) in
    let flag = if msx_music then "\001" else "\000" in
    let len = Bytes.create 8 in
    Bytes.set_int64_be len 0 (Int64.of_int size);
    Msx.restore ~state:(reenvelope 10 (p ^ flag ^ Bytes.to_string len ^ String.make size 'x'))
  in
  check "a saved ROM of a bad size is refused" (Result.is_error (with_rom ~msx_music:true 0x3000));
  check "a saved ROM without MSX-MUSIC is refused" (Result.is_error (with_rom ~msx_music:false 0x4000));
  check "a saved 8KB ROM is taken" (Result.is_ok (with_rom ~msx_music:true 0x2000))

(* 4. The key click. LD A,n is 8 T-states and OUT (n),A 12 with its port
   cycle 9 in: the first OUT lands at 17, the second at 20 + 17 = 37. *)
let click_level = 3096 (* 65024 / 21, rounded *)

let click_code first second =
  [ 0x3e; first; 0xd3; 0xaa; 0x3e; second; 0xd3; 0xaa ] @ [ 0x18; 0xfe ]

let samples ?(rate = clock) t =
  Msx.start_audio t ~rate;
  Msx.step t ~frames:1;
  match Msx.take_audio t with Some b -> int16s b | None -> [||]

let all v a = Array.for_all (( = ) v) a

let key_click () =
  let s = samples (ram_machine (click_code 0xd0 0x50)) in
  check "silent before the click" (all 0 (Array.sub s 0 17));
  check (Printf.sprintf "bit 7 high: the click level from T-state 17 (got %d)" s.(17))
    (all click_level (Array.sub s 17 20));
  check "bit 7 low again at T-state 37" (all 0 (Array.sub s 37 1000));
  (* the bit set/reset word reaches the same pin: 0x0F sets bit 7, 0x0E
     clears it *)
  let s = samples (ram_machine [ 0x3e; 0x0f; 0xd3; 0xab; 0x3e; 0x0e; 0xd3; 0xab; 0x18; 0xfe ]) in
  check "bit set and reset through port 0xAB click too"
    (all 0 (Array.sub s 0 17) && all click_level (Array.sub s 17 20) && all 0 (Array.sub s 37 100));
  (* bit 5 is the cassette write signal: not mixed *)
  let s = samples (ram_machine (click_code 0x70 0x50)) in
  check "bit 5 makes no sound" (all 0 s);
  (* with port C high an input the pins hold: the click stays as it was *)
  let s =
    samples (ram_machine [ 0x3e; 0xd0; 0xd3; 0xaa; 0x3e; 0x8a; 0xd3; 0xab; 0x3e; 0x50; 0xd3; 0xaa; 0x18; 0xfe ])
  in
  check "port C high as an input holds the click" (all click_level (Array.sub s 17 5000));
  (* power-on: the pins are all ones until the BIOS drives port C *)
  let t = ram_machine ~drive:false [ 0x18; 0xfe ] in
  let s = samples t in
  Msx.port_out t 0xaa 0x50;
  Msx.step t ~frames:1;
  let after = match Msx.take_audio t with Some b -> int16s b | None -> [||] in
  check "power-on: the click is high until port C is driven, then low"
    (Array.length s > 0 && all click_level s && Array.length after > 0 && all 0 after);
  (* a later start takes the click as it is *)
  let early = ram_machine (click_code 0xd0 0xd0) and late = ram_machine (click_code 0xd0 0xd0) in
  Msx.start_audio early ~rate:44100;
  Msx.step early ~frames:3;
  Msx.step late ~frames:1;
  Msx.start_audio late ~rate:44100;
  Msx.step late ~frames:2;
  let e = match Msx.take_audio early with Some b -> b | None -> Bytes.empty in
  let l = match Msx.take_audio late with Some b -> b | None -> Bytes.empty in
  let n = Bytes.length l in
  check "a later start, the click held high: the same last samples"
    (n > 0 && Bytes.equal l (Bytes.sub e (Bytes.length e - n) n) && Bytes.get_int16_le l 0 = click_level);
  (* sound on or off, the state bytes are the same *)
  let on = ram_machine (click_code 0xd0 0x50) and off = ram_machine (click_code 0xd0 0x50) in
  Msx.start_audio on ~rate:44100;
  Msx.step on ~frames:2;
  Msx.step off ~frames:2;
  check "clicks with sound on save the bytes sound off saves" (Msx.serialize on = Msx.serialize off);
  (* with sound off, port C writes allocate nothing *)
  let t = ram_machine [ 0x18; 0xfe ] in
  let words n =
    let before = Gc.minor_words () in
    for i = 1 to n do
      Msx.port_out t 0xaa (if i land 1 = 0 then 0xd0 else 0x50);
      Msx.port_out t 0xab (i land 1)
    done;
    Gc.minor_words () -. before
  in
  let small = words 1000 and large = words 100000 in
  check (Printf.sprintf "sound off: port C writes allocate nothing (%.0f vs %.0f)" small large) (small = large)

(* 5. C-BIOS: a cartridge's INIT searches the slots for MSX-MUSIC through
   EXPTBL and RDSLT, as games do, and the boot is unchanged by the ROM. *)
let rom_names = [ "cbios_main_msx2.rom"; "cbios_logo_msx2.rom"; "cbios_sub.rom"; "cbios_music.rom" ]

let roms_dir () =
  List.find_opt
    (fun dir -> List.for_all (fun f -> Sys.file_exists (Filename.concat dir f)) rom_names)
    [ "roms/cbios"; "../roms/cbios"; "../../roms/cbios"; "../../../roms/cbios" ]

let read_file p = In_channel.with_open_bin p In_channel.input_all

(* INIT at 0x4010: for each primary slot p, expanded or not by EXPTBL
   (0xFCC1 + p), every slot ID; RDSLT (0x000C) reads 0x4018-0x401F and
   compares them with the signature at [sig]. The ID found, or 0xFF, goes
   to 0xE000 and 0xA5 to 0xE001. *)
let searching_cart =
  let code =
    [ 0x0e; 0x00;                    (* 4010 LD C,0 *)
      0x21; 0xc1; 0xfc;              (* 4012 p: LD HL,FCC1 *)
      0x06; 0x00; 0x09;              (* 4015 LD B,0; ADD HL,BC *)
      0x7e; 0xe6; 0x80; 0xb1; 0x57;  (* 4018 LD A,(HL); AND 80; OR C; LD D,A *)
      0x21; 0x18; 0x40;              (* 401D s: LD HL,4018 *)
      0xdd; 0x21; 0x60; 0x40;        (* 4020 LD IX,sig *)
      0xc5; 0xd5; 0xe5;              (* 4024 cmp: PUSH BC; PUSH DE; PUSH HL *)
      0x7a; 0xcd; 0x0c; 0x00;        (* 4027 LD A,D; CALL RDSLT *)
      0xe1; 0xd1; 0xc1;              (* 402B POP HL; POP DE; POP BC *)
      0xdd; 0xbe; 0x00;              (* 402E CP (IX+0) *)
      0x20; 0x13;                    (* 4031 JR NZ,next *)
      0x23; 0xdd; 0x23;              (* 4033 INC HL; INC IX *)
      0x7d; 0xfe; 0x20; 0x20; 0xe9;  (* 4036 LD A,L; CP 20; JR NZ,cmp *)
      0x7a;                          (* 403B LD A,D *)
      0x32; 0x00; 0xe0;              (* 403C done: LD (E000),A *)
      0x3e; 0xa5; 0x32; 0x01; 0xe0;  (* 403F LD A,A5; LD (E001),A *)
      0x18; 0xfe;                    (* 4044 JR $ *)
      0x7a; 0xcb; 0x7f; 0x28; 0x07;  (* 4046 next: LD A,D; BIT 7,A; JR Z,np *)
      0xc6; 0x04; 0x57;              (* 404B ADD A,4; LD D,A *)
      0xe6; 0x0c; 0x20; 0xcb;        (* 404E AND 0C; JR NZ,s *)
      0x0c; 0x79;                    (* 4052 np: INC C; LD A,C *)
      0xfe; 0x04; 0x20; 0xba;        (* 4054 CP 4; JR NZ,p *)
      0x3e; 0xff; 0x18; 0xe0 ]       (* 4058 LD A,FF; JR done *)
  in
  let b = Bytes.make 0x4000 '\000' in
  Bytes.blit_string "AB\x10\x40" 0 b 0 4;
  List.iteri (fun i v -> Bytes.set b (0x10 + i) (Char.chr v)) code;
  Bytes.blit_string signature 0 b 0x60 8;
  Bytes.to_string b

let cbios_search roms ~msx_music =
  let t = Msx.create_with ~msx_music ~machine:{ Msx.ram_kb = 512; vram_kb = 128; roms } in
  Msx.load_cartridge ~mapper:Msx.Flat t searching_cart;
  let rec run n =
    if Msx.mem_read t 0xe001 = 0xa5 then Some (Msx.mem_read t 0xe000)
    else if n = 0 then None
    else (Msx.step t ~frames:10; run (n - 1))
  in
  run 100

let cbios () =
  match roms_dir () with
  | None -> Printf.eprintf "SKIP msx_music_test C-BIOS part: no roms/cbios (gitignored)\n%!"
  | Some dir ->
    let roms = List.map (fun f -> read_file (Filename.concat dir f)) rom_names in
    let without_music = List.filteri (fun i _ -> i < 3) roms in
    let found = cbios_search roms ~msx_music:true in
    check
      (Printf.sprintf "C-BIOS RDSLT search finds cbios_music.rom in slot 3-1 (0x87, got %s)"
         (match found with Some v -> Printf.sprintf "0x%02X" v | None -> "nothing"))
      (found = Some 0x87);
    check "without MSX-MUSIC the same search finds none"
      (cbios_search without_music ~msx_music:false = Some 0xff);
    (* C-BIOS inits every ROM with an "AB" header and prints its slot, even
       one with no INIT address: with MSX-MUSIC it writes "Init ROM in slot:
       3.1" on row 8, and the lines after it move down one row. That, the
       cursor row CSRY (0xF3DC) it moved, and
       the stack bytes below the stack pointer its print call left
       (0xF2CC-0xF2E3) are all that differ after 300 frames. *)
    let boot roms =
      let t = Msx.create ~machine:{ Msx.ram_kb = 512; vram_kb = 128; roms } in
      Msx.step t ~frames:300;
      t
    in
    let a = boot roms and b = boot without_music in
    let printed t =
      List.filter (( <> ) "") (List.map String.trim (String.split_on_char '\n' (Msx.screen_text t)))
    in
    let init_line = "Init ROM in slot: 3.1" in
    check "C-BIOS with MSX-MUSIC prints only its init line more"
      (List.filter (( <> ) init_line) (printed a) = printed b
       && List.length (printed a) = List.length (printed b) + 1);
    let csry = 0xf3dc and stale_stack a = a >= 0xf2cc && a <= 0xf2e3 in
    let unexplained = ref [] in
    for addr = 0 to 0xffff do
      if Msx.mem_read a addr <> Msx.mem_read b addr && addr <> csry && not (stale_stack addr) then
        unexplained := addr :: !unexplained
    done;
    check
      (Printf.sprintf "C-BIOS boots the same otherwise (RAM differs at%s)"
         (String.concat "" (List.rev_map (Printf.sprintf " %04x") !unexplained)))
      (!unexplained = [] && Msx.dump_pc a = Msx.dump_pc b
       && Msx.mem_read a csry = Msx.mem_read b csry + 1)

let () =
  slot_search ();
  ports ();
  saves ();
  key_click ();
  cbios ();
  if !failures > 0 then begin
    Printf.eprintf "msx_music_test: %d failure(s)\n%!" !failures;
    exit 1
  end;
  print_endline "msx_music_test: all pass"
