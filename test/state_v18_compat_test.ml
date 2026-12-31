(* Format 18, the last without sections, as the core at b646199 wrote it:
   two states saved by that build's [replay --save-state], as runs of one
   byte. Guest programs set the chips first, so that fields next to each
   other hold different values.

   v18_disk: booted from a disk, with an open FCB read three records deep,
   the WD2793 inside a READ SECTOR and three keys held down.
   v18_cart: a Konami SCC cartridge with its banks and SCC set, under a
   made-up BIOS.
   Both: the PSG, RTC, YM2413 and PPI written, a finished SRCH and an HMMC
   waiting for its next byte. *)

let check name cond = if not cond then failwith name

let state_of_runs path =
  let text = In_channel.with_open_bin path In_channel.input_all in
  let out = Buffer.create 0x180000 in
  String.split_on_char '\n' text
  |> List.concat_map (String.split_on_char ' ')
  |> List.iter (fun run ->
       if run <> "" then
         Scanf.sscanf run "%2x*%d%!" (fun byte n -> Buffer.add_string out (String.make n (Char.chr byte))));
  Buffer.contents out

let restored name state =
  match Msx.restore ~state with Ok t -> t | Error e -> failwith (name ^ ": " ^ e)

let () =
  List.iter
    (fun (name, path, holds) ->
      let old = state_of_runs path in
      check (name ^ ": the fixture is format 18") (old.[String.length Save_formats.magic] = '\018');
      let t = restored name old in
      check (name ^ ": what the machine held is there") (holds t);
      let now = Msx.serialize t in
      (* Every field, put back where format 18 had it: this holds the reader
         of the old format and Save_formats to bytes neither of them made. *)
      check (name ^ ": the sections hold the format 18 fields")
        (Save_formats.v18_payload now = Save_formats.payload old);
      let r = restored (name ^ " again") now in
      check (name ^ ": the sectioned state is stable") (Msx.serialize r = now);
      Msx.step t ~frames:3;
      Msx.step r ~frames:3;
      check (name ^ ": both run on the same") (Msx.serialize r = Msx.serialize t))
    [ ( "v18 disk", "saves/v18_disk.runs",
        fun t ->
          Msx.frame_number t = 2003 && Msx.port_in t 0xa8 = 0xff && Msx.slot3_sel t = 0xae
          && Option.is_some (Msx.disk_image t) );
      ( "v18 cart", "saves/v18_cart.runs",
        fun t ->
          Msx.frame_number t = 2003 && Msx.port_in t 0xa8 = 0xe8
          && Msx.cart_mapper t = Msx.Konami_scc && Msx.mem_read t 0x4000 = 0x13
          && Msx.mem_read t 0xc000 = 0x5a ) ];
  print_endline "state v18 compat: ok"
