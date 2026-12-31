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

(* Writes R#18 at [line] and [cycle], counted from display line 0, and gives
   how far down this picture and the two after it are. *)
let written_at ?(before = 0x00) ~line ~cycle r18 =
  let t = screen () in
  reg t 18 before;
  advance t ~lines:(2 * lines_per_frame) ~cycles:0;
  advance t ~lines:line ~cycles:cycle;
  reg t 18 r18;
  advance t ~lines:(lines_per_frame - line - 1) ~cycles:(cycles_per_line - cycle);
  let this = down t in
  advance t ~lines:lines_per_frame ~cycles:0;
  let next = down t in
  advance t ~lines:lines_per_frame ~cycles:0;
  (this, next, down t)

(* The line of the frame a write of R#18 comes in, from centred, and how far
   down the picture after it is: on openMSX 22.0, by the line where S#2 VR
   falls. The line counter resets 8 lines into the frame for 70 and 23 for 80. *)
let frame_start = 220

let () =
  List.iter
    (fun (r18, moves, expected) ->
      List.iter
        (fun n ->
          let name = Printf.sprintf "R#18 = %02x in line %d of the frame" r18 n in
          let this, next, after = written_at ~line:(frame_start + n) ~cycle:100 r18 in
          check (name ^ ": this picture stays") (this = 0);
          check (name ^ ": the next one") (next = expected);
          check (name ^ ": the one after") (after = moves))
        (if expected = 0 then [ 9; 12; 14; 15; 16; 20; 22; 23; 24 ] else [ 5; 6; 7 ]))
    [ (0x70, -7, -7); (0x70, -7, 0) ];
  List.iter
    (fun (lines, expected) ->
      List.iter
        (fun n ->
          let _, next, after = written_at ~line:(frame_start + n) ~cycle:100 0x80 in
          check (Printf.sprintf "R#18 = 80 in line %d of the frame" n) (next = expected && after = 8))
        lines)
    [ ([ 5; 6; 7; 8; 9; 12; 14; 15; 16; 20; 22 ], 8); ([ 23; 24 ], 0) ]

(* The counter resets 144 ticks into its line: cycle 38. *)
let () =
  let next cycle =
    let _, next, _ = written_at ~line:(frame_start + 23) ~cycle 0x80 in
    next
  in
  check "a write before the reset" (next 37 = 8);
  check "a write after the reset" (next 38 = 0)

let () =
  check "a write in the picture moves the next one" (written_at ~line:100 ~cycle:0 0xf0 = (0, 1, 1));
  check "from the lowest place to the highest" (written_at ~before:0x80 ~line:100 ~cycle:0 0x70 = (8, -7, -7));
  check "from the highest place to the lowest" (written_at ~before:0x70 ~line:100 ~cycle:0 0x80 = (-7, 8, 8))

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
  advance t ~lines:100 ~cycles:0;
  reg t 18 0x0c;
  advance t ~lines:50 ~cycles:0;
  reg t 18 0x02;
  advance t ~lines:(lines_per_frame - 150) ~cycles:0;
  check "each line has its own place"
    (List.map (right t) [ 0; 99; 100; 149; 150; 191 ] = [ 0; 0; 4; 4; -2; -2 ])

(* Saved between the reset and the picture, and with R#18 written since. *)
let () =
  List.iter
    (fun (name, line, later) ->
      let t = screen () in
      reg t 18 0x80;
      advance t ~lines:(lines_per_frame + line) ~cycles:0;
      Option.iter (reg t 18) later;
      let w = State_codec.writer () in
      Vdp.write_state w t;
      Vdp.write_blink w t;
      Vdp.write_adjust w t;
      let r = State_codec.reader (State_codec.finish w) in
      let copy = Vdp.create () in
      Vdp.read_state r copy;
      Vdp.read_blink r copy;
      Vdp.read_adjust r copy;
      State_codec.end_of_input r;
      for n = 1 to 3 do
        advance t ~lines:(if n = 1 then lines_per_frame - line else lines_per_frame) ~cycles:0;
        advance copy ~lines:(if n = 1 then lines_per_frame - line else lines_per_frame) ~cycles:0;
        if n > 1 then
          check (Printf.sprintf "%s: picture %d" name n) (Vdp.frame_rgb copy = Vdp.frame_rgb t)
      done)
    [ ("in the picture", 100, None); ("in the picture, R#18 written", 100, Some 0x00);
      ("after the reset", 250, None); ("after the reset, R#18 written", 250, Some 0x70) ];
  print_endline "vdp_adjust_test: all pass"
