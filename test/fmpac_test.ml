(* The FM-PAC: its page 1 decoding, its YM2413 and its SRAM. Expected values
   come from openMSX 21.0 src/sound/MSXFmPac.cc and share/extensions/
   fmpac.xml (volume 13000, MSX-MUSIC's 9000). No FM-BIOS ships here: the
   ROM is a synthetic 64KB image, each 16KB bank filled with 0x10 + bank,
   "AB" and "PAC2OPLL" at the front of bank 0 as the real one has. *)

let failures = ref 0

let check name cond =
  if not cond then begin
    incr failures;
    Printf.eprintf "FAIL %s\n%!" name
  end

let signature = "PAC2OPLL"

let rom ?(size = 0x10000) () =
  let b = Bytes.init size (fun i -> Char.chr (0x10 + ((i / 0x4000) land 3))) in
  Bytes.fill b 0 0x10 '\000';
  Bytes.blit_string "AB" 0 b 0 2;
  Bytes.blit_string signature 0 b 0x18 8;
  b

let fmpac ?sram () = match Fmpac.create ?sram (rom ()) with Ok f -> f | Error e -> failwith e
let rd = Fmpac.read
let wr = Fmpac.write

let unlock f =
  wr f 0x5ffe 0x4d;
  wr f 0x5fff 0x69

let device () =
  let sized n = Result.is_ok (Fmpac.create (rom ~size:n ())) in
  check "16KB, 32KB and 64KB ROMs are taken" (sized 0x4000 && sized 0x8000 && sized 0x10000);
  check "8KB, 48KB and 128KB are refused"
    (not (sized 0x2000 || sized 0xc000 || sized 0x20000));
  let f = fmpac () in
  check "reset: bank 0 with its signature"
    (String.init 8 (fun i -> Char.chr (rd f (0x4018 + i))) = signature && rd f 0x4100 = 0x10);
  check "reset: 0x7FF6 and 0x7FF7 read 0" (rd f 0x7ff6 = 0 && rd f 0x7ff7 = 0);
  wr f 0x7ff7 0x06;
  check "0x7FF7 keeps bits 0-1 and picks the bank" (rd f 0x7ff7 = 2 && rd f 0x4100 = 0x12);
  wr f 0x7ff7 3;
  check "bank 3" (rd f 0x4100 = 0x13 && rd f 0x7ff5 = 0x13);
  let image = rom ~size:0x8000 () in
  Bytes.set image 0x4100 '\xa5';
  let short = match Fmpac.create image with Ok f -> f | Error e -> failwith e in
  wr short 0x7ff7 3;
  check "a 32KB ROM repeats over the banks: bank 3 is bank 1"
    (rd short 0x4100 = 0xa5 && rd short 0x4101 = 0x11);
  let f = fmpac () in
  wr f 0x4000 0x34;
  unlock f;
  check "0x4D, 0x69 open the SRAM; the store made while closed was dropped" (rd f 0x4000 = 0xff);
  wr f 0x4000 0x12;
  wr f 0x5ffd 0x56;
  check "open: SRAM 0x4000-0x5FFD" (rd f 0x4000 = 0x12 && rd f 0x5ffd = 0x56);
  check "open: the registers read back" (rd f 0x5ffe = 0x4d && rd f 0x5fff = 0x69);
  check "open: 0x6000-0x7FFF reads 0xFF" (rd f 0x6000 = 0xff && rd f 0x7ff5 = 0xff);
  wr f 0x7ff7 1;
  check "open: 0x7FF6 and 0x7FF7 still read back" (rd f 0x7ff7 = 1 && rd f 0x7ff6 = 0);
  check "the SRAM is the caller's" (Bytes.get (Fmpac.sram f) 0 = '\x12');
  wr f 0x5fff 0x00;
  check "another value closes it: the ROM bank again" (rd f 0x4000 = 0x11);
  let f = fmpac () in
  unlock f;
  wr f 0x7ff6 0xff;
  check "0x7FF6 keeps bits 0 and 4" (rd f 0x7ff6 = 0x11);
  check "bit 4 clears the registers: closed" (rd f 0x4100 = 0x10);
  unlock f;
  check "and locks them" (rd f 0x4100 = 0x10);
  (* each register ignores writes while locked: one taken while locked
     and the other after would open the SRAM *)
  wr f 0x5ffe 0x4d;
  wr f 0x7ff6 0x00;
  wr f 0x5fff 0x69;
  check "0x5FFE ignores writes while locked" (rd f 0x4100 = 0x10);
  wr f 0x7ff6 0x10;
  wr f 0x5fff 0x69;
  wr f 0x7ff6 0x00;
  wr f 0x5ffe 0x4d;
  check "0x5FFF ignores writes while locked" (rd f 0x4100 = 0x10);
  wr f 0x7ff6 0x01;
  unlock f;
  check "bit 4 off: they open it again" (rd f 0x4000 = 0xff && rd f 0x5ffe = 0x4d);
  let sram = Bytes.make 8190 '\x5a' in
  let f = fmpac ~sram () in
  unlock f;
  check "an SRAM given at creation" (rd f 0x4123 = 0x5a);
  wr f 0x4123 0x77;
  check "the caller's SRAM takes the stores" (Bytes.get sram 0x123 = '\x77');
  check "an SRAM of another size is refused"
    (match Fmpac.create ~sram:(Bytes.make 8192 '\000') (rom ()) with
     | exception Invalid_argument _ -> true
     | _ -> false)

(* --- the machine --- *)

let jr_self = [ 0x18; 0xfe ]

(* Pages 0, 2 and 3 on RAM (3-2) with [code] at 0, page 1 on slot 1. *)
let machine ?(msx_music = false) () =
  let t =
    Msx.create_with ~msx_music ~machine:{ Msx.ram_kb = 64; vram_kb = 128; roms = [ ""; ""; "" ] }
  in
  Msx.port_out t 0xaa 0x50;
  Msx.port_out t 0xa8 0xff;
  Msx.mem_write t 0xffff 0xaa;
  List.iteri (fun i seg -> Msx.port_out t (0xfc + i) seg) [ 3; 2; 1; 0 ];
  List.iteri (fun i b -> Msx.mem_write t i b) jr_self;
  Msx.port_out t 0xa8 0xf7;
  t

let with_fmpac ?msx_music () =
  let t = machine ?msx_music () in
  let f = fmpac () in
  Msx.insert_fmpac t f;
  (t, f)

(* A YM2413 note through 0x7FF4/0x7FF5 or ports 0x7C/0x7D: instrument 1 at
   full volume on channel 0, F-number 0x15A, block 4, key on. *)
let note_writes = [ (0x30, 0x10); (0x10, 0x5a); (0x20, 0x10 lor (4 lsl 1) lor 1) ]
let mapped t = List.iter (fun (r, v) -> Msx.mem_write t 0x7ff4 r; Msx.mem_write t 0x7ff5 v) note_writes
let ported t = List.iter (fun (r, v) -> Msx.port_out t 0x7c r; Msx.port_out t 0x7d v) note_writes
let rate = 44100
let int16s b = Array.init (Bytes.length b / 2) (fun i -> Bytes.get_int16_le b (2 * i))
let take t = match Msx.take_audio t with Some b -> int16s b | None -> [||]
let loud s = Array.exists (fun v -> abs v > 500) s
let silent s = Array.for_all (( = ) 0) s

let sounds t write =
  Msx.start_audio t ~rate;
  write t;
  Msx.step t ~frames:10;
  take t

let in_slot1 () =
  let t, f = with_fmpac () in
  check "slot 1 page 1 shows bank 0 and its signature"
    (String.init 8 (fun i -> Char.chr (Msx.mem_read t (0x4018 + i))) = signature);
  Msx.port_out t 0xa8 0xd5;
  check "slot 1 pages 0 and 2 read 0xFF" (Msx.mem_read t 0x0000 = 0xff && Msx.mem_read t 0x8000 = 0xff);
  Msx.port_out t 0xa8 0xf7;
  check "0x7FF4/0x7FF5 reach its YM2413" (mapped t; (Fmpac.registers f).(0x30) = 0x10);
  let t, f = with_fmpac () in
  ported t;
  check "ports 0x7C/0x7D do not, while 0x7FF6 bit 0 is clear" ((Fmpac.registers f).(0x30) = 0);
  Msx.mem_write t 0x7ff6 0x01;
  ported t;
  check "they do once it is set" ((Fmpac.registers f).(0x30) = 0x10);
  check "an FM-PAC plays through 0x7FF4/0x7FF5" (loud (sounds (fst (with_fmpac ())) mapped));
  check "not through the ports while disabled" (silent (sounds (fst (with_fmpac ())) ported));
  let t, _ = with_fmpac () in
  Msx.mem_write t 0x7ff6 0x01;
  check "through the ports while enabled" (loud (sounds t ported));
  (* MSX-MUSIC and an FM-PAC are two chips. 0x7FF5 reaches only the
     FM-PAC's: with MSX-MUSIC built in too, the samples are the same. *)
  let both, _ = with_fmpac ~msx_music:true () in
  let alone, _ = with_fmpac () in
  check "0x7FF4/0x7FF5 leave MSX-MUSIC alone" (sounds both mapped = sounds alone mapped);
  (* With 0x7FF6 bit 0, the ports reach both chips: the same note sounds
     at 1 + 9/13 of the FM-PAC's alone. *)
  let both, _ = with_fmpac ~msx_music:true () in
  Msx.mem_write both 0x7ff6 0x01;
  let alone, _ = with_fmpac () in
  Msx.mem_write alone 0x7ff6 0x01;
  let b = sounds both ported and a = sounds alone ported in
  check "the ports reach both chips: (91 + 63) / 91 as loud"
    (Array.length a = Array.length b && loud a
     && Array.for_all2 (fun x y -> abs ((91 * x) - (154 * y)) <= 154) b a);
  (* 13/9 of MSX-MUSIC: the same note on MSX-MUSIC alone *)
  let music = machine ~msx_music:true () in
  let m = sounds music ported in
  let fm, _ = with_fmpac () in
  Msx.mem_write fm 0x7ff6 0x01;
  let p = sounds fm ported in
  check "the FM-PAC weighs 13/9 of MSX-MUSIC"
    (Array.length m = Array.length p && loud m
     && Array.for_all2 (fun x y -> abs ((63 * x) - (91 * y)) <= 91) p m);
  (* plugged with sound on it joins the mix; ejected it leaves *)
  let t = machine () in
  Msx.start_audio t ~rate;
  Msx.insert_fmpac t (fmpac ());
  mapped t;
  Msx.step t ~frames:5;
  check "plugged with sound on, it sounds" (loud (take t));
  Msx.eject_slot1 t;
  Msx.step t ~frames:5;
  let s = take t in
  check "ejected, silence" (silent (Array.sub s 1 (Array.length s - 1)))

let rules () =
  let run sound =
    let t, _ = with_fmpac () in
    if sound then Msx.start_audio t ~rate;
    mapped t;
    Msx.step t ~frames:3;
    Msx.mem_write t 0x7ff6 0x01;
    ported t;
    Msx.step t ~frames:3;
    ignore (Msx.take_audio t);
    Msx.serialize t
  in
  check "the snapshot bytes are the same with sound on or off" (run true = run false);
  let t, _ = with_fmpac () in
  Msx.mem_write t 0x7ff6 0x01;
  let words n =
    let before = Gc.minor_words () in
    for i = 1 to n do
      Msx.mem_write t 0x7ff4 (i land 0x3f);
      Msx.mem_write t 0x7ff5 i;
      Msx.port_out t 0x7c (i land 0x3f);
      Msx.port_out t 0x7d i
    done;
    Gc.minor_words () -. before
  in
  let small = words 1000 and large = words 100_000 in
  check (Printf.sprintf "sound off: FM-PAC writes allocate nothing (%.0f vs %.0f words)" small large)
    (large = small)

let header = 27
let payload s = String.sub s header (String.length s - header)
let wrap v p = Printf.sprintf "OCAML-MSX\000%c" (Char.chr v) ^ Digest.string p ^ p

let saves () =
  let t, f = with_fmpac () in
  Msx.mem_write t 0x5ffe 0x4d;
  Msx.mem_write t 0x5fff 0x69;
  Msx.mem_write t 0x4abc 0x77;
  Msx.mem_write t 0x7ff7 2;
  Msx.mem_write t 0x7ff6 0x01;
  mapped t;
  let s = Msx.serialize t in
  (match Msx.restore ~state:s with
   | Error e -> check ("restore: " ^ e) false
   | Ok r ->
     check "an FM-PAC state round-trips" (Msx.serialize r = s);
     Msx.port_out r 0xa8 0xf7;
     check "restored: SRAM open and kept, bank and enable kept"
       (Msx.mem_read r 0x4abc = 0x77 && Msx.mem_read r 0x7ff7 = 2 && Msx.mem_read r 0x7ff6 = 1);
     match Msx.slot1 r with
     | Fmpac_slot1 g ->
       check "restored: an FM-PAC of its own with the YM2413 registers"
         (g != f && (Fmpac.registers g).(0x30) = 0x10 && (Fmpac.registers g).(0x20) = 0x19)
     | Empty_slot1 | Pac_slot1 _ -> check "restored: FM-PAC present" false);
  (* the FM-PAC's block, from its end: ..., enable, bank, latch, 64 registers *)
  let p = payload s in
  let regs_at = String.length p - (8 * 64) in
  let enable_at = regs_at - (3 * 8) in
  let forge at v =
    let b = Bytes.of_string p in
    Bytes.set_int64_be b at (Int64.of_int v);
    Msx.restore ~state:(wrap 12 (Bytes.to_string b))
  in
  check "the forging gives a state the build takes" (Result.is_ok (forge enable_at 0x01));
  check "SRAM registers set while locked are refused" (Result.is_error (forge enable_at 0x11));
  check "an enable value with other bits is refused" (Result.is_error (forge enable_at 0x02))

let () =
  device ();
  in_slot1 ();
  rules ();
  saves ();
  if !failures > 0 then exit 1;
  print_endline "fmpac_test: all pass"
