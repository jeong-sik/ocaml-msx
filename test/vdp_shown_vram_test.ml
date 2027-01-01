(* A picture has the VRAM each line was shown with, not that of the moment it is
   read. SCREEN 5 in 192 lines; every row has one colour. *)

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
let rows = 192
let lines t n = Vdp.advance t ~cycles:(n * cycles_per_line)
let to_frame_end t = Vdp.advance t ~cycles:(Vdp.cycles_to_frame_end t)
let to_display t = while fst (Vdp.line_now t) <> 0 do lines t 1 done

let bytes_per_row = 128
let page n = n * 0x8000

let fill_row t ~page:n row colour =
  for x = 0 to bytes_per_row - 1 do
    poke t (page n + (row * bytes_per_row) + x) (colour * 0x11)
  done

let fill_page t n colour = for row = 0 to rows - 1 do fill_row t ~page:n row colour done

(* Page 0 in colour 2 and page 1 in colour 4; page 0 shows. *)
let screen ?(r1 = 0x40) ?(r8 = 0x0a) () =
  let t = Vdp.create () in
  List.iter (fun (r, v) -> reg t r v)
    [ (0, 0x06); (1, r1); (2, 0x1f); (5, 0xef); (6, 0x0f); (8, r8); (11, 0) ];
  fill_page t 0 2;
  fill_page t 1 4;
  t

let dots t =
  let w, _ = Vdp.frame_dims t in
  let picture = Vdp.frame_rgb t in
  fun x y ->
    let at = ((y * w) + x) * 3 in
    let rgb = (Char.code picture.[at], Char.code picture.[at + 1], Char.code picture.[at + 2]) in
    match List.find_opt (fun c -> Vdp.palette_rgb t c = rgb) [ 2; 4; 6; 9 ] with
    | Some colour -> colour
    | None -> failwith (Printf.sprintf "dot %d of row %d has a colour nothing drew" x y)

let all_rows t colour =
  let dot = dots t in
  List.for_all (fun row -> dot 0 row = colour && dot 255 row = colour) (List.init rows Fun.id)

(* Two pages: below the picture a game shows the other one and clears this one
   for the next. *)
let () =
  let t = screen () in
  to_display t;
  lines t 200;
  reg t 2 0x3f;
  fill_page t 0 6;
  to_frame_end t;
  check "the page that was shown, as it was" (all_rows t 2);
  lines t lines_per_frame;
  check "the other page in the next frame" (all_rows t 4)

(* A write reaches the rows the beam has not come to. *)
let () =
  let t = screen () in
  to_display t;
  lines t 100;
  List.iter (fun row -> fill_row t ~page:0 row 9) [ 50; 99; 100; 150 ];
  to_frame_end t;
  let dot = dots t in
  check "above the beam: the next frame's" (dot 0 50 = 2 && dot 0 99 = 2);
  check "from the beam's line on: this frame's" (dot 0 100 = 9 && dot 0 150 = 9);
  lines t lines_per_frame;
  let dot = dots t in
  check "all of them in the next frame"
    (List.for_all (fun row -> dot 0 row = 9) [ 50; 99; 100; 150 ])

(* Read in the middle of a frame, the rows below the beam are the last frame's. *)
let () =
  let t = screen () in
  to_display t;
  lines t lines_per_frame;
  lines t 10;
  List.iter (fun row -> fill_row t ~page:0 row 9) [ 5; 50; 150 ];
  lines t 90;
  let dot = dots t in
  check "above the write" (dot 0 5 = 2);
  check "between the write and the beam" (dot 0 50 = 9);
  check "below the beam" (dot 0 150 = 2);
  to_frame_end t;
  let dot = dots t in
  check "at the end of the frame" (dot 0 5 = 2 && dot 0 50 = 9 && dot 0 150 = 9)

(* A sprite moved below the picture. *)
let () =
  let t = screen ~r1:0x42 ~r8:0x08 () in
  for i = 0 to 31 do poke t (0x7800 + i) 0xff done;
  for line = 0 to 15 do poke t (0x7400 + line) 0x09 done;
  List.iteri (fun i v -> poke t (0x7600 + i) v) [ 79; 100; 0; 0; 216 ];
  to_display t;
  lines t 200;
  poke t 0x7601 200;
  to_frame_end t;
  let dot = dots t in
  check "the sprite where it was shown" (dot 104 88 = 9 && dot 204 88 = 2);
  lines t lines_per_frame;
  let dot = dots t in
  check "where it went, a frame later" (dot 104 88 = 2 && dot 204 88 = 9)

(* R#8 VR moves the bytes of the whole VRAM. *)
let () =
  let t = screen () in
  to_display t;
  lines t 200;
  reg t 8 0x02;
  to_frame_end t;
  check "VR written below the picture: the picture stays" (all_rows t 2)

(* A command fills rows while they are shown: the picture is the same however
   the time is cut up. *)
let () =
  let pictures step =
    let t = screen () in
    to_display t;
    lines t 89;
    List.iter (fun (r, v) -> reg t r v)
      [ (36, 0); (37, 0); (38, 90); (39, 0); (40, 0); (41, 1); (42, 60); (43, 0); (44, 0x99);
        (45, 0); (46, 0xc0) ];
    let rec go left =
      if left > 0 then begin
        Vdp.advance t ~cycles:(min step left);
        go (left - step)
      end
    in
    let frame () =
      go (Vdp.cycles_to_frame_end t);
      let dot = dots t in
      (dot 0 90, dot 255 90, Vdp.frame_rgb t)
    in
    let this = frame () in
    (this, frame ())
  in
  let whole = pictures max_int in
  let (left, right, _), (left_later, right_later, _) = whole in
  check "the row the command was in: its start" (left = 9 && right = 2);
  check "and all of it in the next frame" (left_later = 9 && right_later = 9);
  List.iter
    (fun step -> check (Printf.sprintf "in steps of %d cycles" step) (pictures step = whole))
    [ 1; 7; 33; 228 ]

(* A state holds no picture: its copy starts from what it has, and the next
   frames are the same. *)
let () =
  let t = screen () in
  to_display t;
  lines t 100;
  List.iter (fun row -> fill_row t ~page:0 row 9) [ 50; 150 ];
  let w = State_codec.writer () in
  Vdp.write_state w t;
  let r = State_codec.reader (State_codec.finish w) in
  let copy = Vdp.create () in
  Vdp.read_state r copy;
  State_codec.end_of_input r;
  check "restored: all rows as they are now" (dots copy 0 50 = 9 && dots copy 0 150 = 9);
  lines t lines_per_frame;
  lines copy lines_per_frame;
  check "restored: the next picture is the same" (Vdp.frame_rgb copy = Vdp.frame_rgb t)

let () = print_endline "vdp_shown_vram_test: all pass"
