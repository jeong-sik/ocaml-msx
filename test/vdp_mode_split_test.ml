(* A picture whose mode changes on the way down has the rows each mode draws on
   its own: for every pair of modes, the rows above the change are those of a
   whole picture in the first and the rows below it those of a whole picture in
   the second. Where one is 512 dots wide and the other 256, the narrow rows have
   every dot twice. *)

let reg t r v =
  Vdp.io_write t ~port:0x99 v;
  Vdp.io_write t ~port:0x99 (0x80 lor r)

(* Name, R#0 and R#1, display on. *)
let modes =
  [ ("TEXT1", 0x00, 0x50); ("TEXT2", 0x04, 0x50); ("MULTICOLOR", 0x00, 0x48);
    ("GRAPHIC1", 0x00, 0x40); ("GRAPHIC2", 0x02, 0x40); ("GRAPHIC3", 0x04, 0x40);
    ("GRAPHIC4", 0x06, 0x40); ("GRAPHIC5", 0x08, 0x40); ("GRAPHIC6", 0x0a, 0x40);
    ("GRAPHIC7", 0x0e, 0x40) ]

let cycles_per_line = 228
let lines t n = Vdp.advance t ~cycles:(n * cycles_per_line)
let to_display t = while fst (Vdp.line_now t) <> 0 do lines t 1 done

(* The same tables in every mode, and noise in the whole VRAM. *)
let machine (_, r0, r1) =
  let t = Vdp.create () in
  List.iter (fun (r, v) -> reg t r v)
    [ (0, r0); (1, r1); (2, 0x1f); (3, 0xff); (4, 0x03); (5, 0xef); (6, 0x0f); (7, 0x5c);
      (8, 0x08); (10, 0); (11, 0) ];
  let noise = ref 1 in
  let vram = Vdp.vram t in
  for a = 0 to Bytes.length vram - 1 do
    noise := ((!noise * 1103515245) + 12345) land 0x7fffffff;
    Bytes.set vram a (Char.chr ((!noise lsr 16) land 0xff))
  done;
  to_display t;
  t

let finish t = Vdp.advance t ~cycles:(Vdp.cycles_to_frame_end t)

let rows t ~width =
  let w, h = Vdp.frame_dims t in
  let picture = Vdp.frame_rgb t in
  if String.length picture <> w * h * 3 then failwith "the picture is not of its size";
  let times = width / w in
  Array.init h (fun y ->
      String.init (width * 3) (fun i -> picture.[(((y * w) + (i / 3 / times)) * 3) + (i mod 3)]))

let changed_at = 100

let whole mode =
  let t = machine mode in
  finish t;
  t

let split above below =
  let t = machine above in
  lines t (changed_at - 1);
  (* The mode counts from the start of the next line. *)
  Vdp.advance t ~cycles:100;
  let _, r0, r1 = below in
  reg t 0 r0;
  reg t 1 r1;
  finish t;
  t

let () =
  let wholes = List.map (fun mode -> (mode, whole mode)) modes in
  List.iter
    (fun (((above_name, _, _) as above), above_whole) ->
      List.iter
        (fun (((below_name, _, _) as below), below_whole) ->
          let t = split above below in
          let width, height = Vdp.frame_dims t in
          let fail what =
            failwith (Printf.sprintf "%s above %s: %s" above_name below_name what)
          in
          let wide = max (fst (Vdp.frame_dims above_whole)) (fst (Vdp.frame_dims below_whole)) in
          if (width, height) <> (wide, 192) then
            fail (Printf.sprintf "the picture is %d by %d" width height);
          let here = rows t ~width in
          let above_rows = rows above_whole ~width and below_rows = rows below_whole ~width in
          Array.iteri
            (fun y row ->
              let own = if y < changed_at then above_rows else below_rows in
              if row <> own.(y) then fail (Printf.sprintf "row %d is not its mode's" y))
            here)
        wholes)
    wholes;
  print_endline "vdp_mode_split_test: all pass"
