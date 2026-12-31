(* The status registers change at the same cycles as on openMSX.
   vdp_timing_openmsx.py ran a program there that reads them at given lines and
   cycles; its bytes and what it read are in vdp_timing_openmsx.txt. The same
   bytes run here. *)

let origin = 0x4000
let entry_word = 2  (* in the cartridge header *)
let done_flag = 0xc002
let results = 0xc800
let max_frames = 6000

let bytes_of_hex hex =
  List.init (String.length hex / 2) (fun i -> int_of_string ("0x" ^ String.sub hex (2 * i) 2))

type trial = { name : string; bit : int; expected : int list }

let program, trials =
  let lines = In_channel.with_open_text "vdp_timing_openmsx.txt" In_channel.input_lines in
  match List.filter (fun line -> line <> "" && line.[0] <> '#') lines with
  | [] -> failwith "vdp_timing_openmsx.txt is empty"
  | program :: trials ->
    let trial line =
      Scanf.sscanf line "%s %x %[^\n]" (fun hex bit name ->
          { name; bit; expected = List.map (( land ) bit) (bytes_of_hex hex) })
    in
    (Scanf.sscanf program "program %s" bytes_of_hex, List.map trial trials)

let () =
  (* Every page on the RAM: slot 3-2, the mapper segments as the BIOS leaves
     them. The program runs where its cartridge was. *)
  let m =
    Msx.create ~machine:{ Msx.ram_kb = 64; vram_kb = 128; roms = [ String.make 0x4000 '\000' ] }
  in
  Msx.port_out m 0xa8 0xff;
  Msx.mem_write m 0xffff 0xaa;
  List.iteri (fun i segment -> Msx.port_out m (0xfc + i) segment) [ 3; 2; 1; 0 ];
  List.iteri (fun i byte -> Msx.mem_write m (origin + i) byte) program;
  let entry = List.filteri (fun i _ -> i = entry_word || i = entry_word + 1) program in
  List.iteri (Msx.mem_write m) (0xc3 :: entry);
  let rec run frames =
    if Msx.mem_read m done_flag <> 0x5a then begin
      if frames = 0 then failwith "the program did not finish";
      Msx.step m ~frames:1;
      run (frames - 1)
    end
  in
  run max_frames;
  let show values = String.concat " " (List.map (Printf.sprintf "%02x") values) in
  let _, wrong =
    List.fold_left
      (fun (at, wrong) { name; bit; expected } ->
        let here = List.mapi (fun i _ -> Msx.mem_read m (at + i) land bit) expected in
        ( at + List.length expected,
          if here = expected then wrong
          else Printf.sprintf "%s: openMSX %s, here %s" name (show expected) (show here) :: wrong ))
      (results, []) trials
  in
  List.iter prerr_endline (List.rev wrong);
  if wrong <> [] then
    failwith (Printf.sprintf "%d of %d differ from openMSX" (List.length wrong) (List.length trials));
  Printf.printf "vdp_timing_openmsx_test: %d trials as on openMSX\n" (List.length trials)
