(* The commands take as long here as on openMSX. vdp_engine_openmsx.py ran a
   program there that counts how often S#2 still shows CE; its bytes and what
   it counted are in vdp_engine_openmsx.txt. The same bytes run here. *)

let origin = 0x4000
let entry = 0x4010
let done_flag = 0xc002
let results = 0xc800
let max_frames = 6000

let bytes_of_hex hex =
  List.init (String.length hex / 2) (fun i -> int_of_string ("0x" ^ String.sub hex (2 * i) 2))

let program, expected =
  let lines = In_channel.with_open_text "vdp_engine_openmsx.txt" In_channel.input_lines in
  match List.filter (fun line -> line <> "" && line.[0] <> '#') lines with
  | [] -> failwith "vdp_engine_openmsx.txt is empty"
  | program :: trials ->
    let trial line = Scanf.sscanf line "%d %[^\n]" (fun count name -> (name, count)) in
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
  List.iteri (Msx.mem_write m) [ 0xc3; entry land 0xff; entry lsr 8 ];
  let rec run frames =
    if Msx.mem_read m done_flag <> 0x5a then begin
      if frames = 0 then failwith "the program did not finish";
      Msx.step m ~frames:1;
      run (frames - 1)
    end
  in
  run max_frames;
  let wrong =
    List.concat
      (List.mapi
         (fun k (name, count) ->
           let at = results + (2 * k) in
           let here = Msx.mem_read m at lor (Msx.mem_read m (at + 1) lsl 8) in
           if here = count then [] else [ Printf.sprintf "%s: openMSX %d, here %d" name count here ])
         expected)
  in
  List.iter prerr_endline wrong;
  if wrong <> [] then
    failwith (Printf.sprintf "%d of %d differ from openMSX" (List.length wrong) (List.length expected));
  Printf.printf "vdp_engine_openmsx_test: %d commands as on openMSX\n" (List.length expected)
