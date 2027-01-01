(* Register writes the V9938 does not have. openMSX VDP::changeRegister
   drops a write to R#47-R#63, which the indirect port 0x9B reaches when
   R#17 points past R#46 (Return of Jelda and Blade Lords do; we raised
   Invalid_argument on the 47-entry register array). VDP::writeIO treats a
   second 0x99 byte with bits 7 and 6 set (0xC0-0xFF) as neither a
   register write nor an address. Ports 0x99, 0x9A and 0x9B keep the byte they
   last took in one latch (VDP::writeIO's dataLatch). Everything through the I/O
   ports. *)

let failures = ref 0

let check name cond =
  if not cond then begin
    incr failures;
    Printf.eprintf "FAIL %s\n%!" name
  end

let set_reg t r v =
  Vdp.io_write t ~port:0x99 v;
  Vdp.io_write t ~port:0x99 (0x80 lor r)

let () =
  let t = Vdp.create () in
  (* R#17 = 46 with auto-increment: the indirect writes land on R#46 (a
     command register; 0 is STOP), then R#47-R#63 (dropped), then wrap to
     R#0. *)
  set_reg t 17 46;
  let before = Array.copy (Vdp.regs t) in
  let wrote =
    match List.iter (fun v -> Vdp.io_write t ~port:0x9B v) (List.init 19 (fun i -> i)) with
    | () -> true
    | exception Invalid_argument _ -> false
  in
  check "indirect writes past R#46 do not raise" wrote;
  (* R#0 has bits that count from the start of the line. *)
  Vdp.advance t ~cycles:24;
  let after = Vdp.regs t in
  check "R#46 took the first indirect byte" (after.(46) = 0);
  check "R#0 took the byte after the wrap" (after.(0) = 18);
  check "R#17 wrapped to 1" (after.(17) = 1);
  Array.iteri
    (fun r v ->
      if r <> 0 && r <> 17 && r <> 46 then
        check (Printf.sprintf "R#%d untouched by the dropped writes" r) (after.(r) = v))
    before;
  check "the register file stays 47 entries" (Array.length after = 47);

  (* 0x99: value, then 0xC0 | 5. Not a register write, not an address. *)
  let t = Vdp.create () in
  set_reg t 5 0x36;
  Vdp.io_write t ~port:0x99 0x12;
  Vdp.io_write t ~port:0x99 0xc5;
  check "0xC5 does not write R#5" ((Vdp.regs t).(5) = 0x36);
  (* the latch is spent: the next pair is a fresh register write *)
  set_reg t 7 0xf1;
  check "the next pair writes R#7" ((Vdp.regs t).(7) = 0xf1);

  (* The second byte of a pair goes with the byte last written to any of the
     three ports. R#17 = 0x80 | 2 points port 0x9B at R#2 and stays there. *)
  let fresh () =
    let t = Vdp.create () in
    set_reg t 17 0x82;
    set_reg t 16 5;
    t
  in
  let write t port v = Vdp.io_write t ~port v in
  let color t = Vdp.palette_rgb t 5 in
  let painted first second =
    let t = fresh () in
    write t 0x9A first;
    write t 0x9A second;
    color t
  in
  let t = fresh () in
  write t 0x99 0x12;
  write t 0x9A 0x34;
  write t 0x99 0x87;
  check "a palette byte between takes the register's value" ((Vdp.regs t).(7) = 0x34);
  write t 0x9A 0x05;
  check "and the palette pair keeps its own first byte" (color t = painted 0x34 0x05);
  let t = fresh () in
  write t 0x99 0x12;
  write t 0x9B 0x56;
  write t 0x99 0x87;
  check "an indirect write between takes it too" ((Vdp.regs t).(7) = 0x56);
  check "after it wrote its own register" ((Vdp.regs t).(2) = 0x56);
  let t = fresh () in
  write t 0x9A 0x70;
  write t 0x99 0x07;
  write t 0x9A 0x00;
  check "a 0x99 byte between is the palette's first" (color t = painted 0x07 0x00);
  check "which differs from the byte it displaced" (color t <> painted 0x70 0x00);

  (* A state saved between the two bytes of a pair goes on from there. *)
  let saved t =
    let w = State_codec.writer () in
    Vdp.write_state w t;
    State_codec.finish w
  in
  let restore state =
    let r = Vdp.create () in
    Vdp.read_state (State_codec.reader state) r;
    r
  in
  let restored t = restore (saved t) in
  let t = fresh () in
  write t 0x9A 0x70;
  let t = restored t in
  write t 0x9A 0x02;
  check "a restored palette pair" (color t = painted 0x70 0x02);
  let t = fresh () in
  write t 0x99 0xa5;
  let t = restored t in
  write t 0x99 0x87;
  check "a restored register pair" ((Vdp.regs t).(7) = 0xa5);
  (* A build with a latch for each port: its state has the palette's byte, 0x70
     here, and after the address the 0x99 latch, 0x12 here. [held] is the byte
     this build's one latch has in both places. *)
  let from_older_build t ~held =
    let state = saved t in
    let header = String.length "OCAML-MSX" + 2 in
    let digest = 16 and int = 8 in
    let payload =
      Bytes.of_string (String.sub state (header + digest) (String.length state - header - digest))
    in
    let registers = 47 * int and vram = int + Bytes.length (Vdp.vram t) and palette = 16 * int in
    let pending = registers + vram + palette in
    check "the state keeps the waiting palette byte"
      (Bytes.get payload pending = '\001' && Bytes.get_int64_be payload (pending + 1) = held);
    let latch = pending + 1 + int + int in
    check "and the latch after the address" (Bytes.get_int64_be payload latch = held);
    Bytes.set_int64_be payload (pending + 1) 0x70L;
    Bytes.set_int64_be payload latch 0x12L;
    let payload = Bytes.to_string payload in
    restore (String.sub state 0 header ^ Digest.string payload ^ payload)
  in
  let t = fresh () in
  write t 0x9A 0x70;
  let t = from_older_build t ~held:0x70L in
  write t 0x9A 0x02;
  check "an older build's palette pair" (color t = painted 0x70 0x02);
  let t = fresh () in
  write t 0x9A 0x34;
  write t 0x99 0x56;
  let t = from_older_build t ~held:0x56L in
  write t 0x99 0x87;
  check "an older build's register pair, with a palette byte waiting" ((Vdp.regs t).(7) = 0x12);
  write t 0x9A 0x02;
  check "and the palette pair takes the one latch" (color t = painted 0x12 0x02);
  if !failures > 0 then exit 1;
  print_endline "vdp_reg_test: all pass"
