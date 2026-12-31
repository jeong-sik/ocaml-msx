(* A register written after a line interrupt changes the picture from the same
   line on as on openMSX. vdp_line_split_openmsx.py ran a program there; its
   bytes and the lines are in vdp_line_split_openmsx.txt. The same bytes run
   here. *)

let origin = 0x4000
let entry = 0x4010
let parameters = 0xc010
let first_line = 100

type trial = {
  title : string;
  bytes : int list;  (* what the program finds at [parameters] *)
  dot : int;  (* the dot that shows the change *)
  from_100 : int;  (* the frames of five that change from line 100 on *)
  from_101 : int;
}

let program, trials =
  let lines = In_channel.with_open_text "vdp_line_split_openmsx.txt" In_channel.input_lines in
  match List.filter (fun line -> line <> "" && line.[0] <> '#') lines with
  | [] -> failwith "vdp_line_split_openmsx.txt is empty"
  | program :: trials ->
    let hex = Scanf.sscanf program "program %s" Fun.id in
    let trial line =
      Scanf.sscanf line "trial %d %d %d %d %d %d %d %d %[^\n]"
        (fun a b c d e dot from_100 from_101 title ->
          { title; bytes = [ a; b; c; d; e ]; dot; from_100; from_101 })
    in
    (List.init (String.length hex / 2) (fun i -> int_of_string ("0x" ^ String.sub hex (2 * i) 2)),
     List.map trial trials)

let machine () =
  (* Every page on the RAM: slot 3-2, the mapper segments as the BIOS leaves
     them. The program runs where its cartridge was. *)
  let m =
    Msx.create ~machine:{ Msx.ram_kb = 64; vram_kb = 128; roms = [ String.make 0x4000 '\000' ] }
  in
  Msx.port_out m 0xa8 0xff;
  Msx.mem_write m 0xffff 0xaa;
  List.iteri (fun i segment -> Msx.port_out m (0xfc + i) segment) [ 3; 2; 1; 0 ];
  List.iteri (fun i byte -> Msx.mem_write m (origin + i) byte) program;
  List.iteri (Msx.mem_write m) [ 0xc3; entry land 0xff; entry lsr 8 ];
  (* It fills the picture and waits for the first interrupt. *)
  Msx.step m ~frames:10;
  m

let first_changed m dot =
  let w, h = Msx.frame_dims m in
  if (w, h) <> (256, 192) then failwith "the program did not set the screen";
  let picture = Msx.frame_rgb m in
  let colour y = String.sub picture (((y * w) + dot) * 3) 3 in
  let rec go y = if y = h then None else if colour y <> colour 0 then Some y else go (y + 1) in
  go 0

let () =
  let m = machine () in
  let wrong =
    List.filter_map
      (fun trial ->
        List.iteri (fun i byte -> Msx.mem_write m (parameters + i) byte) trial.bytes;
        Msx.step m ~frames:2;
        let lines = List.init 5 (fun _ -> Msx.step m ~frames:1; first_changed m trial.dot) in
        let from y = List.length (List.filter (( = ) (Some y)) lines) in
        let here = (from first_line, from (first_line + 1)) in
        if here = (trial.from_100, trial.from_101) then None
        else
          Some
            (Printf.sprintf "%s: openMSX %d and %d, here %d and %d" trial.title trial.from_100
               trial.from_101 (fst here) (snd here)))
      trials
  in
  List.iter prerr_endline wrong;
  if wrong <> [] then
    failwith (Printf.sprintf "%d of %d differ from openMSX" (List.length wrong) (List.length trials));
  Printf.printf "vdp_line_split_openmsx_test: %d writes as on openMSX\n" (List.length trials)
