(* The VDP command engine: when each command makes its VRAM accesses, and what
   the CPU sees and changes in between.

   The expected cycles come from another program than this library: a script
   that builds the slot tables as openMSX does (VDPAccessSlots.cc, December
   2026: for each tick of a line, the distance to the slot a wait ends in) and
   walks the accesses of each command through them. Every time is the number
   of CPU cycles from the CMR write until S#2 shows CE clear. *)

let failures = ref 0

let check name cond =
  if not cond then begin
    incr failures;
    Printf.eprintf "FAIL %s\n%!" name
  end

let expect name expected got =
  check (Printf.sprintf "%s: %d cycles, not %d" name got expected) (got = expected)

let cycles_per_line = 228
let row = 128  (* bytes in a row of SCREEN 5 *)

let reg t r v =
  Vdp.io_write t ~port:0x99 v;
  Vdp.io_write t ~port:0x99 (0x80 lor r)

let status t n =
  reg t 15 n;
  let v = Vdp.io_read t ~port:0x99 in
  reg t 15 0;
  v

(* A new VDP is at the start of a frame, some lines above the display. *)
let to_display t =
  while fst (Vdp.line_now t) <> 0 do ignore (Vdp.advance t ~cycles:cycles_per_line) done

let ce t = status t 2 land 1 <> 0
let run t cycles = ignore (Vdp.advance t ~cycles)

let poke t a v =
  reg t 14 (a lsr 14);
  Vdp.io_write t ~port:0x99 (a land 0xff);
  Vdp.io_write t ~port:0x99 (0x40 lor ((a lsr 8) land 0x3f));
  Vdp.io_write t ~port:0x98 v

let fill t a n v = for i = 0 to n - 1 do poke t (a + i) v done

(* R#32-R#46 through R#17, CMR last *)
let command ?(sx = 0) ?(sy = 0) ?(dx = 0) ?(dy = 0) ?(nx = 0) ?(ny = 0) ?(col = 0) ?(arg = 0) cmr t =
  reg t 17 32;
  List.iter (Vdp.io_write t ~port:0x9b)
    [ sx land 0xff; sx lsr 8; sy land 0xff; sy lsr 8; dx land 0xff; dx lsr 8;
      dy land 0xff; dy lsr 8; nx land 0xff; nx lsr 8; ny land 0xff; ny lsr 8;
      col; arg; cmr ]

let line = 0x70
let lmmv = 0x80
let lmmm = 0x90
let hmmv = 0xc0
let hmmm = 0xd0
let ymmm = 0xe0

let duration t =
  let rec go n = if ce t then (run t 1; go (n + 1)) else n in
  go 0

type screen = Off | Sprites_off | Sprites_on

let screen5 ?(line = 10) ?(cycle = 46) screen =
  let t = Vdp.create () in
  reg t 0 0x06;
  reg t 1 (match screen with Off -> 0x00 | Sprites_off | Sprites_on -> 0x40);
  reg t 8 (match screen with Sprites_off -> 0x0a | Off | Sprites_on -> 0x08);
  to_display t;
  run t ((line * cycles_per_line) + cycle);
  t

let timed ?line ?cycle screen start =
  let t = screen5 ?line ?cycle screen in
  start t;
  duration t

let expect_each_screen name ?line ?cycle start (off, sprites_off, sprites_on) =
  expect (name ^ ", screen off") off (timed ?line ?cycle Off start);
  expect (name ^ ", sprites off") sprites_off (timed ?line ?cycle Sprites_off start);
  expect (name ^ ", sprites on") sprites_on (timed ?line ?cycle Sprites_on start)

(* A VDP saved and read back *)
let restored t =
  let w = State_codec.writer () in
  Vdp.write_state w t;
  Vdp.write_search_state w t;
  Vdp.write_engine w t;
  let r = State_codec.reader (State_codec.finish w) in
  let q = Vdp.create () in
  Vdp.read_state r q;
  Vdp.read_search_state r q;
  Vdp.read_engine r q;
  State_codec.end_of_input r;
  q

(* The first accesses of each command, from cycle 46 of line 10: the wait after
   the CMR write, the waits inside a unit and from one to the next, and the
   longer one at the end of a row. By hand for HMMV with the screen off: cycle
   46 is tick 276 after the line's sync; the first slot 112 ticks on is 388,
   46 after that 436, and that is 160 ticks or 26.7 cycles from the start. *)
let () =
  List.iter
    (fun (name, start, times) -> expect_each_screen name start times)
    [
      ("POINT", command ~sx:9 ~sy:300 0x40, (11, 12, 13));
      ("PSET", command ~dx:9 ~dy:50 0x50, (19, 22, 29));
      ("SRCH, two dots", command ~sx:254 ~sy:300 ~col:9 0x60, (30, 33, 34));
      ("HMMV, two bytes", command ~dy:50 ~nx:4 ~ny:1 hmmv, (27, 33, 39));
      ("HMMV, two rows", command ~dy:50 ~nx:2 ~ny:2 hmmv, (37, 44, 50));
      ("HMMM, two bytes", command ~sy:300 ~dy:50 ~nx:4 ~ny:1 hmmm, (37, 38, 50));
      ("HMMM, two rows", command ~sy:300 ~dy:50 ~nx:2 ~ny:2 hmmm, (47, 49, 61));
      ("YMMM, two bytes", command ~sy:300 ~dx:252 ~dy:50 ~ny:1 ymmm, (33, 33, 50));
      ("YMMM, two rows", command ~sy:300 ~dx:254 ~dy:50 ~ny:2 ymmm, (43, 49, 55));
      ("LMMV, two dots", command ~dy:50 ~nx:2 ~ny:1 lmmv, (35, 44, 55));
      ("LMMV, two rows", command ~dy:50 ~nx:1 ~ny:2 lmmv, (46, 54, 61));
      ("LMMM, two dots", command ~sy:300 ~dy:50 ~nx:2 ~ny:1 lmmm, (41, 44, 71));
      ("LMMM, two rows", command ~sy:300 ~dy:50 ~nx:1 ~ny:2 lmmm, (51, 54, 77));
      ("LINE, three dots", command ~dy:50 ~nx:2 ~ny:1 line, (69, 76, 82));
    ]

(* The slots change at tick 162 of a line, cycle 27: to those of the display in
   the last line of the frame, back in the first of the border. *)
let () =
  List.iter
    (fun (line, cycle, times) ->
      expect_each_screen
        (Printf.sprintf "HMMV of three bytes from line %d cycle %d" line cycle)
        ~line ~cycle (command ~dy:50 ~nx:6 ~ny:1 hmmv) times)
    [
      (260, 224, (40, 40, 41));
      (261, 27, (36, 41, 48));
      (191, 46, (35, 44, 50));
      (191, 224, (40, 40, 40));
      (192, 27, (36, 36, 36));
      (9, 224, (40, 40, 41));
    ]

(* Commands of many lines: in the display, across its end, and from the border
   into the next frame *)
let () =
  List.iter
    (fun (name, start, times) ->
      List.iter2
        (fun line times ->
          expect_each_screen (Printf.sprintf "%s from line %d" name line) ~line start times)
        [ 10; 185; 255 ] times)
    [
      ("HMMV", command ~dy:100 ~nx:256 ~ny:12 hmmv,
       [ (12666, 16036, 16809); (12666, 13002, 13058); (12666, 15686, 16364) ]);
      ("LMMV", command ~dy:100 ~nx:128 ~ny:12 lmmv,
       [ (25142, 31837, 35277); (25142, 27669, 28947); (25142, 31481, 34733) ]);
      ("HMMM", command ~dy:100 ~nx:256 ~ny:12 hmmm,
       [ (23514, 25066, 35019); (23514, 24037, 27342); (23514, 24981, 34335) ]);
      ("LMMM", command ~dy:100 ~nx:128 ~ny:12 lmmm,
       [ (33386, 34032, 47251); (33386, 33730, 42294); (33386, 34005, 48076) ]);
      ("YMMM", command ~dy:100 ~ny:12 ymmm,
       [ (16814, 17706, 31917); (16814, 16890, 17781); (16814, 17674, 30717) ]);
      ("LINE", command ~dy:100 ~nx:250 ~ny:40 line,
       [ (5115, 5617, 6302); (5115, 5269, 5429); (5115, 5478, 6026) ]);
    ]

(* The CPU writes VRAM [c + d] cycles after the command starts, for each d of
   the list and every c up to 59. A pair (c, n): from c on the command takes n
   cycles, until the next pair. The YMMM has cycles in which the VDP spends a
   slot on a read of no use before the CPU's, the LMMM one in which it has no
   room for the second write. *)
let () =
  List.iter
    (fun (name, start, screen, writes, ends) ->
      let expected c = List.fold_left (fun n (from, m) -> if from <= c then m else n) 0 ends in
      for c = 0 to 59 do
        let t = screen5 screen in
        start t;
        let n = ref 0 in
        List.iter
          (fun d ->
            run t (c + d - !n);
            n := c + d;
            poke t 0x1ff00 0)
          writes;
        let through_save = restored t in
        let what = Printf.sprintf "%s with a CPU write at cycle %d" name c in
        expect what (expected c) (c + List.fold_left max 0 writes + duration t);
        expect (what ^ ", saved then") (expected c)
          (c + List.fold_left max 0 writes + duration through_save)
      done)
    [
      ("HMMV", command ~dy:50 ~nx:16 ~ny:1 hmmv, Off, [ 0 ],
        [ (0, 75); (10, 78); (12, 75); (18, 78); (20, 75); (26, 78); (28, 75); (34, 78);
        (36, 75); (42, 77); (44, 75); (50, 77); (52, 75); (57, 77) ]);
      ("HMMV", command ~dy:50 ~nx:16 ~ny:1 hmmv, Sprites_off, [ 0 ],
        [ (0, 97); (9, 102); (15, 97); (31, 102); (36, 97); (52, 102); (57, 97) ]);
      ("HMMV", command ~dy:50 ~nx:16 ~ny:1 hmmv, Sprites_on, [ 0 ],
        [ (0, 103); (10, 114); (21, 103); (26, 114); (42, 103); (47, 114) ]);
      ("YMMM", command ~sy:300 ~dx:244 ~dy:50 ~ny:1 ymmm, Sprites_off, [ 0 ],
        [ (0, 76); (9, 86); (15, 76); (20, 86); (25, 76); (31, 86); (36, 76); (41, 86);
        (42, 81); (47, 76); (52, 86); (53, 81); (57, 76) ]);
      ("LMMM", command ~sy:300 ~dy:50 ~nx:4 ~ny:1 lmmm, Sprites_on, [ 0; 12 ],
        [ (0, 135); (11, 141); (30, 135); (31, 141) ]);
    ]

(* What the CPU sees and changes while a command runs *)
let () =
  let t = screen5 Off in
  command ~dy:50 ~nx:0 ~ny:1 ~col:0x11 hmmv t;
  run t 100;
  check "a command half done shows CE" (ce t);
  check "a command half done has written its first bytes only"
    (Vdp.vram_read t (50 * row) = 0x11 && Vdp.vram_read t ((50 * row) + 127) = 0);
  reg t 44 0x22;
  ignore (duration t);
  check "HMMV takes R#44 as it is at each byte"
    (Vdp.vram_read t (50 * row) = 0x11 && Vdp.vram_read t ((50 * row) + 127) = 0x22);

  let t = screen5 Off in
  fill t (100 * row) row 0x11;
  command ~sy:100 ~dy:101 ~nx:0 ~ny:1 hmmm t;
  run t 100;
  fill t (100 * row) row 0x22;
  ignore (duration t);
  check "a copy reads its source as it goes"
    (Vdp.vram_read t (101 * row) = 0x11 && Vdp.vram_read t ((101 * row) + 127) = 0x22);

  (* LMMV reads the byte at cycle 14.7 and writes it at 18.7. *)
  let written_between op =
    let t = screen5 Off in
    command ~dy:50 ~nx:1 ~ny:1 ~col:(if op = 0 then 5 else 0) (lmmv lor op) t;
    run t 16;
    poke t (50 * row) 0x77;
    ignore (duration t);
    Vdp.vram_read t (50 * row)
  in
  check "LMMV puts the other dot of the byte back as it read it" (written_between 0 = 0x50);
  check "a transparent dot writes nothing" (written_between 8 = 0x77)

(* How commands end and start *)
let () =
  let filling () =
    let t = screen5 Off in
    command ~dy:80 ~nx:0 ~ny:100 ~col:0x66 hmmv t;
    run t 200;
    t
  in
  let t = filling () in
  reg t 46 0;
  check "STOP drops CE" (not (ce t));
  run t 5000;
  check "STOP leaves the rest" (Vdp.vram_read t (179 * row) = 0);

  let t = filling () in
  let start = command ~dy:50 ~nx:4 ~ny:1 hmmv in
  start t;
  expect "a command in place of a running one" (timed ~line:11 ~cycle:18 Off start) (duration t);

  let t = filling () in
  reg t 0 0x04;
  run t (2 * cycles_per_line);
  check "leaving GRAPHIC 4-7 ends the command" (not (ce t));
  command ~dy:80 ~nx:0 ~ny:1 ~col:0x77 hmmv t;
  check "outside GRAPHIC 4-7 no command starts" (not (ce t));
  run t 5000;
  check "nor writes" (Vdp.vram_read t (80 * row) = 0x66);

  let t = screen5 Off in
  command ~dy:50 ~nx:516 ~ny:1 ~col:0x33 hmmv t;
  ignore (duration t);
  check "NX has ten bits: 516 dots go to the end of the row"
    (Vdp.vram_read t ((50 * row) + 127) = 0x33 && Vdp.vram_read t (51 * row) = 0);

  let t = screen5 Off in
  command ~sx:100 ~sy:300 ~dy:50 ~nx:4 ~ny:2 hmmm t;
  run t 30;
  check "S#8 shows the X the copy reads from" (status t 8 = 102);
  ignore (duration t);
  check "S#8 is back at SX when the copy is done" (status t 8 = 100)

(* A command saved at any cycle goes on like the original. *)
let () =
  List.iter
    (fun (name, start, cycles) ->
      List.iter
        (fun screen ->
          for c = 0 to cycles do
            let t = screen5 screen in
            for i = 0 to 255 do poke t (i * 3) i done;
            fill t (120 * row) row 0x5a;
            start t;
            run t c;
            let q = restored t in
            let n = duration t in
            check (Printf.sprintf "%s saved after %d cycles ends with the original" name c)
              (duration q = n && Bytes.equal (Vdp.vram t) (Vdp.vram q))
          done)
        [ Off; Sprites_off; Sprites_on ])
    [ ("LMMM", command ~sx:3 ~dx:7 ~dy:120 ~nx:3 ~ny:2 (lmmm lor 3), 60);
      ("HMMM", command ~sx:4 ~dx:8 ~dy:120 ~nx:6 ~ny:2 hmmm, 60);
      ("YMMM", command ~dx:250 ~dy:120 ~ny:2 ymmm, 60);
      ("LMMV", command ~dx:7 ~dy:120 ~nx:3 ~ny:2 ~col:6 (lmmv lor 2), 60);
      ("LINE", command ~dx:7 ~dy:120 ~nx:5 ~ny:2 ~col:6 line, 60);
      ("PSET", command ~dx:7 ~dy:120 ~col:6 0x50, 20);
      ("SRCH", command ~sx:250 ~col:9 0x60, 60);
      ("POINT", command ~sx:3 0x40, 12) ]

(* A build that kept only the time a command had left saved CE with the whole
   result in VRAM: read back, the command is over. *)
let () =
  let t = screen5 Off in
  command ~dy:50 ~nx:0 ~ny:4 ~col:0x11 hmmv t;
  let w = State_codec.writer () in
  Vdp.write_state w t;
  List.iter (State_codec.put_int w) [ 0; 400; 512_000_000 ];
  let r = State_codec.reader (State_codec.finish w) in
  let q = Vdp.create () in
  Vdp.read_state r q;
  Vdp.read_finished_command r q;
  State_codec.end_of_input r;
  check "a command saved with its time left is over" (ce t && not (ce q));
  run q 5000;
  check "and writes no more" (Vdp.vram_read q (50 * row) = 0)

let () =
  if !failures > 0 then begin
    Printf.eprintf "vdp_engine_test: %d failure(s)\n%!" !failures;
    exit 1
  end
  else print_endline "vdp_engine_test: all pass"
