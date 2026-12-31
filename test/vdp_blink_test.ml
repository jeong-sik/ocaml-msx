(* When the R#13 blink and the field change (openMSX VDP::changeRegister and
   VDP::frameStart). vdp_screens_openmsx_test has what they show. *)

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
let ntsc_lines = 262
let pal_lines = 313
let next_frame t = ignore (Vdp.advance t ~cycles:(ntsc_lines * cycles_per_line))

(* A new VDP is at the start of a frame, some lines above the display. *)
let to_display t =
  while fst (Vdp.line_now t) <> 0 do ignore (Vdp.advance t ~cycles:cycles_per_line) done

(* SCREEN 5 on page 1: its first dot is colour 15, and colour 2 on page 0,
   which shows while the blink is ON. *)
let pages ?r13 () =
  let t = Vdp.create () in
  List.iter (fun (r, v) -> reg t r v) [ (8, 0x0a); (0, 0x06); (1, 0x40); (2, 0x3f) ];
  (* The mode counts from the start of the line. *)
  ignore (Vdp.advance t ~cycles:24);
  poke t 0x0000 0x20;
  poke t 0x8000 0xf0;
  Option.iter (reg t 13) r13;
  t

let blinks_on t =
  let picture = Vdp.frame_rgb t in
  let dot = (Char.code picture.[0], Char.code picture.[1], Char.code picture.[2]) in
  if dot = Vdp.palette_rgb t 2 then true
  else if dot = Vdp.palette_rgb t 15 then false
  else failwith "neither page"

let watch t frames = List.init frames (fun _ -> next_frame t; blinks_on t)

(* How many frames in a row show the same *)
let runs shown =
  List.fold_left
    (fun runs on ->
      match runs with
      | (last, n) :: rest when last = on -> (last, n + 1) :: rest
      | _ -> (on, 1) :: runs)
    [] shown
  |> List.rev

let () =
  check "R#13 = 0 does not blink" (runs (watch (pages ()) 40) = [ (false, 40) ]);
  check "R#13 = 11: 10 frames each"
    (runs (watch (pages ~r13:0x11 ()) 40) = [ (true, 10); (false, 10); (true, 10); (false, 10) ]);
  check "R#13 = 21: 20 ON, 10 OFF"
    (runs (watch (pages ~r13:0x21 ()) 60) = [ (true, 20); (false, 10); (true, 20); (false, 10) ]);
  check "no OFF period: always ON" (runs (watch (pages ~r13:0x10 ()) 40) = [ (true, 40) ]);
  check "no ON period: always OFF" (runs (watch (pages ~r13:0x01 ()) 40) = [ (false, 40) ]);
  let t = pages ~r13:0x11 () in
  check "a write starts over" (List.for_all Fun.id (watch t 7));
  reg t 13 0x11;
  check "a write of the same value too" (runs (watch t 20) = [ (true, 10); (false, 10) ])

(* A write while the blink is OFF, in the middle of the picture: the lines
   above it keep the page they were shown with. *)
let () =
  let t = pages ~r13:0x01 () in
  List.iter (fun line -> poke t (line * 128) 0x20; poke t (0x8000 + (line * 128)) 0xf0) [ 50; 150 ];
  to_display t;
  ignore (Vdp.advance t ~cycles:(100 * cycles_per_line));
  reg t 13 0x10;
  ignore (Vdp.advance t ~cycles:(100 * cycles_per_line));
  let picture = Vdp.frame_rgb t in
  let dot line =
    let at = line * 256 * 3 in
    (Char.code picture.[at], Char.code picture.[at + 1], Char.code picture.[at + 2])
  in
  check "the lines above the write" (dot 50 = Vdp.palette_rgb t 15);
  check "the lines below the write" (dot 150 = Vdp.palette_rgb t 2)

let field t =
  reg t 15 2;
  let s2 = Vdp.io_read t ~port:0x99 in
  reg t 15 0;
  s2 land 2 <> 0

(* The first line of the frame, counted from display line 0. *)
let field_line ~r9 ~lines =
  let t = Vdp.create () in
  reg t 9 r9;
  (* R#9 NT counts from the next frame on. *)
  next_frame t;
  to_display t;
  let before = field t in
  let rec go line =
    if line = lines then failwith "the field does not change"
    else begin
      ignore (Vdp.advance t ~cycles:cycles_per_line);
      if field t <> before then line + 1 else go (line + 1)
    end
  in
  go 0

let () =
  List.iter
    (fun (name, r9, lines, above) ->
      let line = field_line ~r9 ~lines in
      check (Printf.sprintf "%s: the frame starts %d lines above the display, not %d" name above
               (lines - line))
        (lines - line = above))
    [ ("NTSC, 192 lines", 0x00, ntsc_lines, 42); ("NTSC, 212 lines", 0x80, ntsc_lines, 32);
      ("PAL, 192 lines", 0x02, pal_lines, 69); ("PAL, 212 lines", 0x82, pal_lines, 59) ]

let saved t =
  let w = State_codec.writer () in
  Vdp.write_state w t;
  Vdp.write_blink w t;
  State_codec.finish w

let restored ?(blink = true) t =
  let r = State_codec.reader (saved t) in
  let copy = Vdp.create () in
  Vdp.read_state r copy;
  if blink then begin
    Vdp.read_blink r copy;
    State_codec.end_of_input r
  end;
  copy

(* Saved after any frame, the blink and the field go on as they would have. *)
let () =
  let ahead = 55 and saves = 55 in
  let r13 = 0x23 in
  let shown = watch (pages ~r13 ()) (saves + ahead) in
  let t = pages ~r13 () in
  for frame = 0 to saves - 1 do
    let copy = restored t in
    check (Printf.sprintf "saved before frame %d: the field" frame) (field copy = field t);
    check (Printf.sprintf "saved before frame %d: the blink" frame)
      (watch copy ahead = List.filteri (fun k _ -> k >= frame && k < frame + ahead) shown);
    next_frame t
  done;
  let t = pages ~r13 () in
  ignore (watch t 27);
  check "a state without the blink starts it over"
    (runs (watch (restored ~blink:false t) 25) = [ (true, 20); (false, 5) ]);
  print_endline "vdp_blink_test: all pass"
