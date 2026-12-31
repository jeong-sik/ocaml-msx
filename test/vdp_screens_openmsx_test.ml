(* The display shows what openMSX shows. vdp_screens_openmsx.py made each of the
   set-ups in vdp_screens_openmsx.txt there and kept a digest of every 8 lines
   of the picture. *)

let band = 8
let cycles_per_frame = 262 * 228

type scene = {
  title : string;
  regs : (int * int) list;
  fills : (int * int * int) list;  (* start, count, seed *)
  size : int * int;
  frames : (int * string list) list;
      (* S#2 EO once the picture is over and the next frame has begun, and the
         digests *)
}

let words line = List.tl (String.split_on_char ' ' line)

let scenes =
  let lines = In_channel.with_open_text "vdp_screens_openmsx.txt" In_channel.input_lines in
  let rec scene = function
    | [] -> []
    | title :: regs :: fills :: size :: rest ->
      let is_frame line = String.starts_with ~prefix:"frame " line in
      let frames, rest =
        (List.to_seq rest |> Seq.take_while is_frame |> List.of_seq,
         List.to_seq rest |> Seq.drop_while is_frame |> List.of_seq)
      in
      let frame line =
        match words line with
        | field :: bands -> (int_of_string field, bands)
        | [] -> failwith "a frame without a field"
      in
      { title = String.concat " " (words title);
        regs = List.map (fun w -> Scanf.sscanf w "%d=%x" (fun r v -> (r, v))) (words regs);
        fills = List.map (fun w -> Scanf.sscanf w "%x,%x,%x" (fun a n s -> (a, n, s))) (words fills);
        size = Scanf.sscanf size "size %d %d" (fun w h -> (w, h));
        frames = List.map frame frames }
      :: scene rest
    | line :: _ -> failwith ("a scene cut short at: " ^ line)
  in
  scene (List.filter (fun line -> line <> "" && line.[0] <> '#') lines)

let reg t r v =
  Vdp.io_write t ~port:0x99 v;
  Vdp.io_write t ~port:0x99 (0x80 lor r)

let fill t (start, count, seed) =
  let state = ref seed in
  for at = start to start + count - 1 do
    if at = start || at land 0x3fff = 0 then begin
      reg t 14 (at lsr 14);
      Vdp.io_write t ~port:0x99 (at land 0xff);
      Vdp.io_write t ~port:0x99 (0x40 lor ((at lsr 8) land 0x3f))
    end;
    state := ((!state * 1103515245) + 12345) land 0x7fffffff;
    Vdp.io_write t ~port:0x98 ((!state lsr 16) land 0xff)
  done

let field t =
  reg t 15 2;
  let s2 = Vdp.io_read t ~port:0x99 in
  reg t 15 0;
  (s2 lsr 1) land 1

let next_frame t = ignore (Vdp.advance t ~cycles:cycles_per_frame)

let bands t =
  let w, h = Vdp.frame_dims t in
  let picture = Vdp.frame_rgb t in
  let row = w * 3 in
  List.init ((h + band - 1) / band) (fun k ->
      let first = k * band in
      let rows = min band (h - first) in
      String.sub (Digest.to_hex (Digest.string (String.sub picture (first * row) (rows * row)))) 0 8)

let problems scene =
  let t = Vdp.create () in
  List.iter (fun (r, v) -> if r <> 1 then reg t r v) scene.regs;
  (* The mode, and with it the order of the bytes in VRAM, counts from the start
     of the line. *)
  ignore (Vdp.advance t ~cycles:24);
  List.iter (fill t) scene.fills;
  reg t 14 0;
  reg t 1 (List.assoc 1 scene.regs);
  (* R#18 has its effect on the second picture. *)
  next_frame t;
  next_frame t;
  if field t <> fst (List.hd scene.frames) then next_frame t;
  if Vdp.frame_dims t <> scene.size then [ "the size" ]
  else
    List.concat
      (List.mapi
         (fun n (expected_field, expected) ->
           if n > 0 then next_frame t;
           let wrong =
             List.concat
               (List.mapi (fun k (a, b) -> if a = b then [] else [ k * band ])
                  (List.combine expected (bands t)))
           in
           (if field t = expected_field then [] else [ Printf.sprintf "frame %d: the field" n ])
           @
           match wrong with
           | [] -> []
           | first :: _ ->
             [ Printf.sprintf "frame %d: %d of %d bands, the first at line %d" n
                 (List.length wrong) (List.length expected) first ])
         scene.frames)

let () =
  let wrong = List.concat_map (fun s -> List.map (fun p -> s.title ^ ": " ^ p) (problems s)) scenes in
  List.iter prerr_endline wrong;
  if wrong <> [] then failwith "the display differs from openMSX";
  Printf.printf "vdp_screens_openmsx_test: %d screens as on openMSX\n" (List.length scenes)
