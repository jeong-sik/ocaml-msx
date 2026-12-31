(* The register bits that count from the next line on (openMSX
   VDP::syncAtNextLine): the screen mode, blanking, sprites off and the
   horizontal adjust. A line starts 144 ticks after its sync, 230 after the
   line interrupt of the line before: cycle 24 here, where that interrupt comes
   at cycle 214. *)

let check name cond = if not cond then failwith name

let reg t r v =
  Vdp.io_write t ~port:0x99 v;
  Vdp.io_write t ~port:0x99 (0x80 lor r)

let poke t a v =
  reg t 14 (a lsr 14);
  Vdp.io_write t ~port:0x99 (a land 0xff);
  Vdp.io_write t ~port:0x99 (0x40 lor ((a lsr 8) land 0x3f));
  Vdp.io_write t ~port:0x98 v

let cycles_per_line = 228
let lines_per_frame = 262
let line_start = 24
let run t cycles = ignore (Vdp.advance t ~cycles)

(* A new VDP is at the start of a frame, some lines above the display. *)
let to_display t =
  while fst (Vdp.line_now t) <> 0 do ignore (Vdp.advance t ~cycles:cycles_per_line) done

(* SCREEN 5, every dot in colour 9 and the border in colour 10, with a column of
   16x16 sprites in colour 4 over the dots 100 to 115 of lines 80 to 143. *)
let screen () =
  let t = Vdp.create () in
  List.iter (fun (r, v) -> reg t r v)
    [ (0, 0x06); (1, 0x42); (2, 0x1f); (5, 0xef); (6, 0x0f); (7, 0x0a); (8, 0x08); (11, 0) ];
  for a = 0 to (192 * 128) - 1 do poke t a 0x99 done;
  for i = 0 to 31 do poke t (0x7800 + i) 0xff done;
  for sprite = 0 to 3 do
    for line = 0 to 15 do poke t (0x7400 + (sprite * 16) + line) 0x04 done;
    List.iteri
      (fun i v -> poke t (0x7600 + (sprite * 4) + i) v)
      [ 79 + (sprite * 16); 100; 0; 0 ]
  done;
  poke t (0x7600 + 16) 216;
  to_display t;
  t

type dot = Picture | Border | Sprite | Other

let dot t x y =
  let w, _ = Vdp.frame_dims t in
  let shown = Vdp.frame_rgb t in
  let at = ((y * w) + x) * 3 in
  let rgb = (Char.code shown.[at], Char.code shown.[at + 1], Char.code shown.[at + 2]) in
  if rgb = Vdp.palette_rgb t 9 then Picture
  else if rgb = Vdp.palette_rgb t 10 then Border
  else if rgb = Vdp.palette_rgb t 4 then Sprite
  else Other

(* The picture in which [r] was written on line 100 at [cycle]. *)
let written ~cycle r v =
  let t = screen () in
  run t (lines_per_frame * cycles_per_line);
  run t ((100 * cycles_per_line) + cycle);
  reg t r v;
  run t (((lines_per_frame - 100) * cycles_per_line) - cycle);
  t

(* What dot [x] shows on the lines around the write, which changes the line it
   comes in only before the line's start. *)
let changes_a_line name r v ~x ~before ~after =
  let shown cycle = List.map (dot (written ~cycle r v) x) [ 99; 100; 101 ] in
  List.iter
    (fun cycle ->
      check (Printf.sprintf "%s in cycle %d changes that line" name cycle)
        (shown cycle = [ before; after; after ]))
    [ 0; line_start - 1 ];
  List.iter
    (fun cycle ->
      check (Printf.sprintf "%s in cycle %d changes the next line" name cycle)
        (shown cycle = [ before; before; after ]))
    [ line_start; 60; 227 ]

let () =
  changes_a_line "BL" 1 0x02 ~x:10 ~before:Picture ~after:Border;
  changes_a_line "SPD" 8 0x0a ~x:105 ~before:Sprite ~after:Picture;
  changes_a_line "the horizontal adjust" 18 0x08 ~x:0 ~before:Picture ~after:Border

(* The last of two writes in one line counts. *)
let () =
  let t = screen () in
  run t ((100 * cycles_per_line) + 60);
  reg t 1 0x02;
  run t 50;
  reg t 1 0x42;
  run t ((lines_per_frame - 100) * cycles_per_line - 110);
  check "BL cleared and set again shows no blank line"
    (List.for_all (fun y -> dot t 10 y = Picture) [ 99; 100; 101; 102 ])

(* The other bits of the same registers count at once. *)
let () =
  let t = screen () in
  run t ((200 * cycles_per_line) + 100);
  check "F without IE0: no interrupt" (not (Vdp.int_active t));
  reg t 1 0x62;
  check "IE0 counts at once" (Vdp.int_active t);
  reg t 1 0x42;
  check "and so does its end" (not (Vdp.int_active t))

let ce t =
  reg t 15 2;
  let s2 = Vdp.io_read t ~port:0x99 in
  reg t 15 0;
  s2 land 1 <> 0

(* The mode: the order of the bytes in VRAM and the command engine follow it. *)
let () =
  let t = screen () in
  run t 60;
  reg t 0 0x0e;
  poke t 0x7001 0x11;
  check "SCREEN 8 in cycle 60: this line still has the order of SCREEN 5"
    (Vdp.vram_read t 0x7001 = 0x11);
  run t (cycles_per_line - 60 + line_start);
  poke t 0x7003 0x22;
  check "from the next line on it has the order of SCREEN 8"
    (Vdp.vram_read t 0x13801 = 0x22);
  let t = screen () in
  run t 60;
  List.iter (fun (r, v) -> reg t r v) [ (40, 0); (41, 0); (42, 100); (43, 0); (45, 0); (46, 0xc0) ];
  reg t 0 0x04;
  run t (cycles_per_line - 60);
  check "SCREEN 4 in cycle 60: the command goes on in this line" (ce t);
  run t 60;
  check "and ends in the next" (not (ce t))

(* A mode without commands ends the running one as it starts, so that no byte
   goes where the new mode would put it. HMMV fills in the lower border, where it
   writes about every 8 cycles; the 46 starts are the cycles between two writes
   and more. *)
let () =
  List.iter
    (fun (name, r0) ->
      for start = 0 to 45 do
        let t = Vdp.create () in
        List.iter (fun (r, v) -> reg t r v) [ (0, r0); (1, 0x40); (8, 0x0a) ];
        to_display t;
        run t ((200 * cycles_per_line) + 60 + start);
        List.iter (fun (r, v) -> reg t r v)
          [ (36, 0); (37, 0); (38, 0); (39, 1); (40, 0); (41, 0); (42, 200); (43, 0); (44, 0x55);
            (45, 0); (46, 0xc0) ];
        run t 60;
        reg t 0 0x04;
        run t (cycles_per_line - 120 - start + line_start - 1);
        check (name ^ ": the command runs until the next line starts") (ce t);
        run t 1;
        check (name ^ ": SCREEN 4 ends it there") (not (ce t));
        let vram = Bytes.copy (Vdp.vram t) in
        run t cycles_per_line;
        check (name ^ ": and nothing more is written") (Bytes.equal vram (Vdp.vram t))
      done)
    [ ("SCREEN 5", 0x06); ("SCREEN 6", 0x08); ("SCREEN 7", 0x0a); ("SCREEN 8", 0x0e) ]

(* However the time is cut up, the picture is the same. The steps divide 2310, so
   that the writes come at the same cycles. *)
let () =
  let picture step =
    let t = written ~cycle:0 18 0x08 in
    let line, cycle = Vdp.line_now t in
    check "at the start of a picture" ((line, cycle) = (0, 0));
    let total = lines_per_frame * cycles_per_line in
    let rec go at =
      if at < total then begin
        if at mod 2310 = 0 then reg t 18 (at / 2310 land 0x0f);
        if at mod 4620 = 0 then reg t 1 (if at / 4620 land 1 = 0 then 0x42 else 0x02);
        run t (min step (total - at));
        go (at + step)
      end
    in
    go 0;
    Vdp.frame_rgb t
  in
  let whole = picture 21 in
  List.iter
    (fun step -> check (Printf.sprintf "in steps of %d cycles" step) (picture step = whole))
    [ 1; 7; 10; 33; 66; 77; 105 ]

(* Saved while a bit waits. *)
let () =
  let t = screen () in
  run t (lines_per_frame * cycles_per_line);
  run t ((100 * cycles_per_line) + 60);
  reg t 1 0x02;
  reg t 18 0x03;
  let w = State_codec.writer () in
  Vdp.write_state w t;
  Vdp.write_waiting w t;
  let r = State_codec.reader (State_codec.finish w) in
  let copy = Vdp.create () in
  Vdp.read_state r copy;
  Vdp.read_waiting r copy;
  State_codec.end_of_input r;
  let rest = ((lines_per_frame - 100) * cycles_per_line) - 60 in
  run t rest;
  run copy rest;
  check "restored: the line of the write shows" (dot copy 10 100 = Picture);
  check "restored: the next is blank" (dot copy 10 101 = Border);
  reg t 1 0x42;
  reg copy 1 0x42;
  run t (lines_per_frame * cycles_per_line);
  run copy (lines_per_frame * cycles_per_line);
  check "restored: the next picture is the same" (Vdp.frame_rgb copy = Vdp.frame_rgb t);
  let forged entries =
    let w = State_codec.writer () in
    List.iter (State_codec.put_int w) entries;
    match Vdp.read_waiting (State_codec.reader (State_codec.finish w)) (Vdp.create ()) with
    | () -> false
    | exception State_codec.Invalid_state _ -> true
  in
  check "a bit that does not wait is refused" (forged [ 1; 1; 0x20 ]);
  check "a register without such bits is refused" (forged [ 1; 7; 0x01 ]);
  print_endline "vdp_line_start_test: all pass"
