(* When R#18 moves the picture (openMSX VDP::scheduleLineCountReset and
   VDP::execHorAdjust). vdp_screens_openmsx_test has where to. *)

let check name cond = if not cond then failwith name

let reg t r v =
  Vdp.io_write t ~port:0x99 v;
  Vdp.io_write t ~port:0x99 (0x80 lor r)

let cycles_per_line = 228
let lines_per_frame = 262
let advance t ~lines ~cycles = ignore (Vdp.advance t ~cycles:((lines * cycles_per_line) + cycles))
let border = 10
let picture = 9

(* SCREEN 5 with every dot in the colour [picture]. *)
let screen () =
  let t = Vdp.create () in
  List.iter (fun (r, v) -> reg t r v)
    [ (0, 0x06); (1, 0x40); (2, 0x1f); (7, border); (8, 0x0a) ];
  for a = 0 to (192 * 128) - 1 do
    reg t 14 (a lsr 14);
    Vdp.io_write t ~port:0x99 (a land 0xff);
    Vdp.io_write t ~port:0x99 (0x40 lor ((a lsr 8) land 0x3f));
    Vdp.io_write t ~port:0x98 (picture * 0x11)
  done;
  t

let colour t =
  let shown = Vdp.frame_rgb t in
  fun x y ->
    let at = ((y * 256) + x) * 3 in
    let rgb = (Char.code shown.[at], Char.code shown.[at + 1], Char.code shown.[at + 2]) in
    if rgb = Vdp.palette_rgb t picture then `Picture
    else if rgb = Vdp.palette_rgb t border then `Border
    else failwith "neither the picture nor the border"

(* The rows of border above the picture, less those below it. *)
let down t =
  let colour = colour t in
  let rec border_from y step = if colour 128 y = `Border then 1 + border_from (y + step) step else 0 in
  border_from 0 1 - border_from 191 (-1)

(* The dots of border left of the picture on row [y], less those right of it. *)
let right t y =
  let colour = colour t in
  let rec border_from x step = if colour x y = `Border then 1 + border_from (x + step) step else 0 in
  border_from 0 1 - border_from 255 (-1)

(* Writes R#18 at [line] and [cycle] of a frame, and gives how far down the
   picture of that frame and the one after it are. *)
let written_at ?(before = 0x00) ~line ~cycle r18 =
  let t = screen () in
  reg t 18 before;
  advance t ~lines:(2 * lines_per_frame) ~cycles:0;
  advance t ~lines:line ~cycles:cycle;
  reg t 18 r18;
  advance t ~lines:(lines_per_frame - line - 1) ~cycles:(cycles_per_line - cycle);
  let this = down t in
  advance t ~lines:lines_per_frame ~cycles:0;
  (this, down t)

(* The line counter resets 15 lines into the frame, 8 lines for 70 and 23 for
   80. The lines are those openMSX 22.0 has, by where S#2 VR falls. *)
let () =
  List.iter
    (fun (r18, moves, lines, expected) ->
      List.iter
        (fun line ->
          let name = Printf.sprintf "R#18 = %02x in line %d of the frame" r18 line in
          let this, next = written_at ~line ~cycle:100 r18 in
          check (name ^ ": this picture") (this = expected);
          check (name ^ ": the next one") (next = moves))
        lines)
    [ (0x70, -7, [ 5; 6; 7 ], -7);
      (0x70, -7, [ 8; 9; 12; 14; 15; 16; 20; 22; 23; 24 ], 0);
      (0x80, 8, [ 5; 6; 7; 8; 9; 12; 14; 15; 16; 20; 22 ], 8);
      (0x80, 8, [ 23; 24 ], 0) ]

(* The counter resets 144 ticks into its line: cycle 24. *)
let () =
  check "a write before the reset" (fst (written_at ~line:23 ~cycle:23 0x80) = 8);
  check "a write after the reset" (fst (written_at ~line:23 ~cycle:24 0x80) = 0)

let in_the_picture = 142

let () =
  let written_at = written_at ~line:in_the_picture ~cycle:0 in
  check "a write in the picture moves the next one" (written_at 0xf0 = (0, 1));
  check "from the lowest place to the highest" (written_at ~before:0x80 0x70 = (8, -7));
  check "from the highest place to the lowest" (written_at ~before:0x70 0x80 = (-7, 8))

(* R#9 counts from the reset on for where the picture starts, but at once for how
   many lines it has: LN written in between leaves it 10 lines too high or too
   low for a frame. *)
let () =
  List.iter
    (fun (before, after, line, expected) ->
      let t = screen () in
      reg t 9 before;
      advance t ~lines:((2 * lines_per_frame) + line) ~cycles:0;
      reg t 9 after;
      advance t ~lines:(lines_per_frame - line) ~cycles:0;
      let first = (colour t) 128 0 = `Picture in
      advance t ~lines:lines_per_frame ~cycles:0;
      check (Printf.sprintf "R#9 = %02x to %02x in line %d of the frame" before after line)
        (first = expected && (colour t) 128 0 = `Picture))
    [ (0x00, 0x80, 10, true); (0x00, 0x80, 20, false); (0x80, 0x00, 10, true);
      (0x80, 0x00, 20, true) ]

(* The field changes once a frame wherever the picture goes. *)
let () =
  let field t =
    reg t 15 2;
    let s2 = Vdp.io_read t ~port:0x99 in
    reg t 15 0;
    s2 land 2
  in
  let t = screen () in
  List.iteri
    (fun n r18 ->
      let before = field t in
      reg t 18 r18;
      advance t ~lines:lines_per_frame ~cycles:0;
      check (Printf.sprintf "frame %d, R#18 = %02x: the field changes" n r18) (field t <> before))
    [ 0x80; 0x70; 0x80; 0x80; 0x70; 0x70; 0x00; 0x80; 0x00; 0x70; 0x00 ]

(* The horizontal half counts for each line. *)
let () =
  let t = screen () in
  advance t ~lines:42 ~cycles:0;
  advance t ~lines:100 ~cycles:0;
  reg t 18 0x0c;
  advance t ~lines:50 ~cycles:0;
  reg t 18 0x02;
  advance t ~lines:(lines_per_frame - 150) ~cycles:0;
  check "each line has its own place"
    (List.map (right t) [ 0; 99; 100; 149; 150; 191 ] = [ 0; 0; 4; 4; -2; -2 ])

let frame_of t =
  let w = State_codec.writer () in
  Vdp.write_frame w t;
  State_codec.finish w

(* Reads into a new VDP what [write] wrote of [t] after its state. *)
let copied t write read =
  let w = State_codec.writer () in
  Vdp.write_state w t;
  Vdp.write_blink w t;
  write w;
  let r = State_codec.reader (State_codec.finish w) in
  let copy = Vdp.create () in
  Vdp.read_state r copy;
  Vdp.read_blink r copy;
  read r copy;
  State_codec.end_of_input r;
  copy

(* Saved anywhere in a frame, and with R#18 written since. *)
let () =
  List.iter
    (fun (name, line, later) ->
      let t = screen () in
      reg t 18 0x80;
      advance t ~lines:(lines_per_frame + line) ~cycles:0;
      Option.iter (reg t 18) later;
      let copy = copied t (fun w -> Vdp.write_frame w t) Vdp.read_frame in
      check (name ^ ": the same place") (frame_of copy = frame_of t);
      List.iter (fun v -> advance v ~lines:(lines_per_frame - line) ~cycles:0) [ t; copy ];
      for n = 1 to 2 do
        List.iter (fun v -> advance v ~lines:lines_per_frame ~cycles:0) [ t; copy ];
        check (Printf.sprintf "%s: picture %d" name n) (Vdp.frame_rgb copy = Vdp.frame_rgb t)
      done)
    [ ("before the reset", 10, None); ("before the reset, R#18 written", 10, Some 0x70);
      ("after the reset", 30, None); ("after the reset, R#18 written", 30, Some 0x70);
      ("in the picture", in_the_picture, None);
      ("in the picture, R#18 written", in_the_picture, Some 0x00) ]

(* The builds before saved how far down the picture was, and the next one once
   the reset had been. *)
let () =
  List.iter
    (fun (r9, lines) ->
      List.iter
        (fun (r18, moves) ->
          let t = screen () in
          reg t 9 r9;
          reg t 18 r18;
          advance t ~lines:lines_per_frame ~cycles:100;
          advance t ~lines ~cycles:0;
          for line = 0 to lines - 1 do
            let reset = line >= 15 + moves && snd (Vdp.line_now t) >= 24 in
            let old w =
              State_codec.put_int w moves;
              let above = fst (Vdp.line_now t) < 0 in
              State_codec.put_bool w (reset && above);
              if reset && above then State_codec.put_int w moves
            in
            let copy = copied t old Vdp.read_adjust in
            check (Printf.sprintf "R#9 = %02x, R#18 = %02x, saved in line %d by an older build" r9 r18 line)
              (frame_of copy = frame_of t);
            let without = copied t ignore (fun _ _ -> ()) in
            check (Printf.sprintf "R#9 = %02x, R#18 = %02x, saved in line %d without a place" r9 r18 line)
              (frame_of without = frame_of t);
            advance t ~lines:1 ~cycles:0
          done)
        [ (0x00, 0); (0x80, 8); (0x70, -7) ])
    [ (0x00, 262); (0x82, 313) ];
  print_endline "vdp_adjust_test: all pass"
