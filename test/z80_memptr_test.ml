(* MEMPTR, the Z80's internal address register, where openMSX CPUCore sets it
   (setMemPtr). Only BIT n,(HL) shows it: F5 and F3 are its bits 13 and 11. Each
   case runs a program and then BIT 0,(HL) with HL = 0, where the address itself
   would give 0. At power-on MEMPTR is 0xFFFF, which shows as 0x28, so a case
   that expects 0x08, 0x20 or 0 is one the program set. Addresses around 0x2000
   tell 0x1FFF (0x08) from the next one (0x20). *)

let ram = Bytes.make 0x10000 '\000'
let read a = Char.code (Bytes.get ram a)
let write a v = Bytes.set ram a (Char.chr (v land 0xff))
let failures = ref 0

let check name cond =
  if not cond then begin
    incr failures;
    Printf.eprintf "FAIL %s\n%!" name
  end

let cpu () =
  Z80.create ~m1_wait:1 ~read:(fun ~at:_ -> read) ~write:(fun ~at:_ -> write)
    ~port_in:(fun ~at:_ _ -> 0) ~port_out:(fun ~at:_ _ _ -> ())

let code at bytes = List.iteri (fun i b -> write (at + i) b) bytes

(* F5 and F3 of a BIT 0,(HL) at the PC *)
let shown z =
  code (Z80.dump_pc z) [ 0xcb; 0x46 ];
  Z80.set_hl z 0;
  ignore (Z80.step z);
  Z80.dump_f z land 0x28

(* [f] 0xFF has Z and C set: the conditions NZ and NC are false. *)
let after ?(org = 0x100) ?(a = 0) ?(bc = 0) ?(de = 0x5000) ?(hl = 0x4000) ?(ix = 0) ?(steps = 1)
    ?(words = []) program =
  Bytes.fill ram 0 0x10000 '\000';
  List.iter (fun (at, v) -> write at (v land 0xff); write (at + 1) (v lsr 8)) words;
  code org program;
  let z = cpu () in
  Z80.set_af z ((a lsl 8) lor 0xff);
  Z80.set_bc z bc;
  Z80.set_de z de;
  Z80.set_hl z hl;
  Z80.set_ix z ix;
  Z80.set_sp z 0xf000;
  Z80.set_pc z org;
  for _ = 1 to steps do ignore (Z80.step z) done;
  z

let stack v = [ (0xf000, v) ]

let untouched = 0x28  (* as at power-on *)

let () =
  let case name expected z =
    let got = shown z in
    check (Printf.sprintf "%s: 0x%02x, not 0x%02x" name got expected) (got = expected)
  in
  case "NOP" untouched (after [ 0x00 ]);
  (* loads through an address: the next one *)
  case "LD A,(BC)" 0x20 (after ~bc:0x1fff [ 0x0a ]);
  case "LD A,(DE)" 0x20 (after ~de:0x1fff [ 0x1a ]);
  case "LD A,(nn)" 0x20 (after [ 0x3a; 0xff; 0x1f ]);
  case "LD HL,(nn)" 0x20 (after [ 0x2a; 0xff; 0x1f ]);
  case "LD (nn),HL" 0x20 (after [ 0x22; 0xff; 0x1f ]);
  case "LD BC,(nn)" 0x20 (after [ 0xed; 0x4b; 0xff; 0x1f ]);
  case "LD (nn),BC" 0x20 (after [ 0xed; 0x43; 0xff; 0x1f ]);
  case "LD A,(HL) leaves it" untouched (after ~hl:0x1000 [ 0x7e ]);
  (* stores of A: A, and the low byte without a carry into it *)
  case "LD (BC),A" 0x08 (after ~a:0x1f ~bc:0x40ff [ 0x02 ]);
  case "LD (DE),A" 0x08 (after ~a:0x1f ~de:0x40ff [ 0x12 ]);
  case "LD (nn),A" 0x08 (after ~a:0x1f [ 0x32; 0xff; 0x40 ]);
  case "OUT (n),A" 0x08 (after ~a:0x1f [ 0xd3; 0xff ]);
  (* ports read and written through BC or A: the next one *)
  case "IN A,(n)" 0x20 (after ~a:0x1f [ 0xdb; 0xff ]);
  case "IN D,(C)" 0x20 (after ~bc:0x1fff [ 0xed; 0x50 ]);
  case "OUT (C),D" 0x20 (after ~bc:0x1fff [ 0xed; 0x51 ]);
  (* 16-bit sums: the first operand and one *)
  case "ADD HL,BC" 0x20 (after ~hl:0x1fff [ 0x09 ]);
  case "ADD IX,BC" 0x20 (after ~ix:0x1fff [ 0xdd; 0x09 ]);
  case "ADC HL,BC" 0x20 (after ~hl:0x1fff [ 0xed; 0x4a ]);
  case "SBC HL,BC" 0x20 (after ~hl:0x1fff [ 0xed; 0x42 ]);
  (* (IX+d): the address *)
  let ix = 0x1ffe in
  case "LD D,(IX+1)" 0x08 (after ~ix [ 0xdd; 0x56; 0x01 ]);
  case "LD (IX+1),D" 0x08 (after ~ix [ 0xdd; 0x72; 0x01 ]);
  case "LD (IX+1),n" 0x08 (after ~ix [ 0xdd; 0x36; 0x01; 0x55 ]);
  case "ADD A,(IX+1)" 0x08 (after ~ix [ 0xdd; 0x86; 0x01 ]);
  case "INC (IX+1)" 0x08 (after ~ix [ 0xdd; 0x34; 0x01 ]);
  case "SET 0,(IX+1)" 0x08 (after ~ix [ 0xdd; 0xcb; 0x01; 0xc6 ]);
  check "BIT 0,(IX+1) shows its own address"
    (Z80.dump_f (after ~ix [ 0xdd; 0xcb; 0x01; 0x46 ]) land 0x28 = 0x08);
  (* jumps: the target, and for an absolute one whether or not it is taken *)
  case "JP nn" 0x20 (after [ 0xc3; 0x00; 0x20 ]);
  case "JP NZ,nn not taken" 0x20 (after [ 0xc2; 0x00; 0x20 ]);
  case "CALL nn" 0x20 (after [ 0xcd; 0x00; 0x20 ]);
  case "CALL NZ,nn not taken" 0x20 (after [ 0xc4; 0x00; 0x20 ]);
  case "JP (HL) leaves it" untouched (after ~hl:0x2000 [ 0xe9 ]);
  case "JR" 0x20 (after ~org:0x1ff0 [ 0x18; 0x10 ]);
  case "JR Z taken" 0x20 (after ~org:0x1ff0 [ 0x28; 0x10 ]);
  case "JR NZ not taken leaves it" untouched (after ~org:0x1000 [ 0x20; 0x10 ]);
  case "DJNZ taken" 0x20 (after ~org:0x1ff0 ~bc:0x0200 [ 0x10; 0x10 ]);
  case "DJNZ not taken leaves it" untouched (after ~org:0x1000 ~bc:0x0100 [ 0x10; 0x10 ]);
  case "RET" 0x20 (after ~words:(stack 0x2000) [ 0xc9 ]);
  case "RET Z taken" 0x20 (after ~words:(stack 0x2000) [ 0xc8 ]);
  case "RET NZ not taken leaves it" untouched (after ~words:(stack 0x2000) [ 0xc0 ]);
  case "RETN" 0x20 (after ~words:(stack 0x2000) [ 0xed; 0x45 ]);
  case "RST" 0x00 (after [ 0xff ]);
  case "EX (SP),HL" 0x20 (after ~words:(stack 0x2000) [ 0xe3 ]);
  case "POP BC leaves it" untouched (after ~words:(stack 0x1000) [ 0xc1 ]);
  (* RRD and RLD: HL + 1 *)
  case "RRD" 0x20 (after ~hl:0x1fff [ 0xed; 0x67 ]);
  case "RLD" 0x20 (after ~hl:0x1fff [ 0xed; 0x6f ]);
  (* blocks. LD A,(0x1FFE) and LD A,(0x1FFF) first leave 0x1FFF and 0x2000. *)
  let from_1fff = [ 0x3a; 0xfe; 0x1f ] and from_2000 = [ 0x3a; 0xff; 0x1f ] in
  case "CPI counts up" 0x20 (after ~bc:5 ~steps:2 (from_1fff @ [ 0xed; 0xa1 ]));
  case "CPD counts down" 0x08 (after ~bc:5 ~steps:2 (from_2000 @ [ 0xed; 0xa9 ]));
  case "CPIR that repeats: its own address and one" 0x20
    (after ~org:0x2000 ~a:1 ~bc:5 [ 0xed; 0xb1 ]);
  case "CPIR at its end counts up" 0x20 (after ~bc:1 ~steps:2 (from_1fff @ [ 0xed; 0xb1 ]));
  case "LDI leaves it" 0x20 (after ~bc:5 ~steps:2 (from_2000 @ [ 0xed; 0xa0 ]));
  case "LDIR that repeats: its own address and one" 0x20 (after ~org:0x2000 ~bc:2 [ 0xed; 0xb0 ]);
  case "LDIR at its end leaves it" 0x08 (after ~bc:1 ~steps:2 (from_1fff @ [ 0xed; 0xb0 ]));
  case "INI: BC before the count, and one" 0x20 (after ~bc:0x2000 [ 0xed; 0xa2 ]);
  case "IND: BC before the count, less one" 0x08 (after ~bc:0x2000 [ 0xed; 0xaa ]);
  case "OUTI: BC after the count, and one" 0x08 (after ~bc:0x2000 [ 0xed; 0xa3 ]);
  case "OUTD: BC after the count, less one" 0x08 (after ~bc:0x2100 [ 0xed; 0xab ]);
  (* interrupts: where they go *)
  let interrupted z =
    check "the interrupt is taken" (Z80.interrupt z > 0);
    z
  in
  case "IM 1" 0x00 (interrupted (after ~steps:3 [ 0xed; 0x56; 0xfb; 0x00 ]));
  case "IM 2" 0x20
    (interrupted
       (after ~a:0x10 ~steps:4 ~words:[ (0x10ff, 0x2000) ] [ 0xed; 0x47; 0xed; 0x5e; 0xfb; 0x00 ]));
  (* a saved Z80 goes on with it *)
  let z = after ~bc:0x1fff [ 0x0a ] in
  let w = State_codec.writer () in
  Z80.write_state w z;
  Z80.write_memptr w z;
  let r = State_codec.reader (State_codec.finish w) in
  let z = cpu () in
  Z80.read_state r z;
  Z80.read_memptr r z;
  case "a restored Z80" 0x20 z;
  if !failures > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failures;
    exit 1
  end
  else print_endline "z80_memptr_test: all pass"
