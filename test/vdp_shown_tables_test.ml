(* The tables an observer reads are those of the picture: what a program writes
   below it for the next one is not in them. *)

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
let lines t n = Vdp.advance t ~cycles:(n * cycles_per_line)
let to_frame_end t = Vdp.advance t ~cycles:(Vdp.cycles_to_frame_end t)
let to_display t = while fst (Vdp.line_now t) <> 0 do lines t 1 done

let machine regs =
  let t = Vdp.create () in
  List.iter (fun (r, v) -> reg t r v) ((8, 0x08) :: regs);
  t

let print t ~at text = String.iteri (fun i c -> poke t (at + i) (Char.code c)) text
let text_rows t = String.split_on_char '\n' (Vdp.shown_text t)
let row t n = String.trim (List.nth (text_rows t) n)

(* SCREEN 1 with two name tables: the one that was shown is cleared below the
   picture, and a sprite moves. *)
let () =
  let t = machine [ (0, 0); (1, 0x40); (2, 0x06); (5, 0x36); (6, 0x07) ] in
  let sprite = 0x1b00 in
  print t ~at:0x1800 "FIRST";
  print t ~at:0x1c00 "SECOND";
  List.iteri (fun i v -> poke t (sprite + i) v) [ 80; 100; 1; 15; 0xd0 ];
  to_display t;
  lines t 100;
  poke t 0x1805 (Char.code '!');
  lines t 100;
  reg t 2 0x07;
  print t ~at:0x1800 "     ";
  poke t (sprite + 1) 104;
  to_frame_end t;
  let shown = Vdp.shown t in
  let cell a = Char.code shown.vram.[a] in
  check "the mode" (shown.mode = Vdp.Graphic1);
  check "the name table that was shown" (shown.regs.(2) = 0x06 && row t 0 = "FIRST!");
  check "the sprite where it was" (cell (sprite + 1) = 100 && Vdp.vram_read t (sprite + 1) = 104);
  lines t lines_per_frame;
  let shown = Vdp.shown t in
  check "the other table a frame later" (shown.regs.(2) = 0x07 && row t 0 = "SECOND");
  check "the sprite where it went" (Char.code shown.vram.[sprite + 1] = 104)

(* Read in the middle of a frame, they are as new as the beam. *)
let () =
  let t = machine [ (0, 0); (1, 0x40); (2, 0x06) ] in
  to_display t;
  lines t lines_per_frame;
  lines t 10;
  print t ~at:0x1800 "NEW";
  check "before the next line is drawn" (row t 0 = "");
  lines t 1;
  check "after it" (row t 0 = "NEW")

(* 80 columns, from the 4K table R#2 selects with its bits 6 to 2. *)
let () =
  List.iter
    (fun (r2, names) ->
      let t = machine [ (0, 0x04); (1, 0x50); (2, r2) ] in
      let line n = String.init 80 (fun i -> Char.chr (Char.code 'A' + ((n + i) mod 26))) in
      for n = 0 to 26 do print t ~at:(names + (n * 80)) (line n) done;
      to_frame_end t;
      lines t lines_per_frame;
      check "TEXT2: 24 rows of 80" (text_rows t = List.init 24 line @ [ "" ]);
      reg t 9 0x80;
      lines t lines_per_frame;
      check "and 27 in 212 lines" (text_rows t = List.init 27 line @ [ "" ]))
    [ (0x03, 0); (0x07, 0x1000); (0x43, 0x10000) ]

(* 40 columns, and a table above 32K. *)
let () =
  let t = machine [ (0, 0); (1, 0x50); (2, 0x22) ] in
  print t ~at:0x8800 "TOP";
  print t ~at:(0x8800 + (23 * 40)) (String.make 39 '-' ^ "\x7f");
  to_frame_end t;
  lines t lines_per_frame;
  let rows = text_rows t in
  check "TEXT1: 24 rows of 40"
    (List.length rows = 25
     && List.for_all (fun r -> String.length r = 40) (List.filteri (fun i _ -> i < 24) rows));
  check "TEXT1: the first and the last row"
    (row t 0 = "TOP" && List.nth rows 23 = String.make 39 '-' ^ ".")

(* A state holds no picture: its copy has the tables as they are. *)
let () =
  let t = machine [ (0, 0); (1, 0x40); (2, 0x06) ] in
  print t ~at:0x1800 "OLD";
  to_display t;
  lines t 200;
  print t ~at:0x1800 "NEW";
  to_frame_end t;
  check "what was shown" (row t 0 = "OLD");
  let w = State_codec.writer () in
  Vdp.write_state w t;
  let r = State_codec.reader (State_codec.finish w) in
  let copy = Vdp.create () in
  Vdp.read_state r copy;
  State_codec.end_of_input r;
  check "restored: what is there" (row copy 0 = "NEW")

let () = print_endline "vdp_shown_tables_test: all pass"
