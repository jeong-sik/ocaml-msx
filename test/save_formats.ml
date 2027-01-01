(* Saved states taken apart. Tests that forge an older format start from
   [v18_payload]: what formats 1-18 held, one run of fields, is in the
   sections of today's state (State_section) in another order. *)

let magic = "OCAML-MSX\000"
let header = String.length magic + 1 + 16
let payload state = String.sub state header (String.length state - header)

let wrap ~version payload =
  magic ^ String.make 1 (Char.chr version) ^ Digest.string payload ^ payload

let int n =
  let b = Bytes.create 8 in
  Bytes.set_int64_be b 0 (Int64.of_int n);
  Bytes.to_string b

(* A run of bytes read from the front *)
type cursor = { bytes : string; mutable at : int }

let cursor bytes = { bytes; at = 0 }
let left c = String.length c.bytes - c.at

let take c n =
  let s = String.sub c.bytes c.at n in
  c.at <- c.at + n;
  s

let rest c = take c (left c)
let ints c n = take c (8 * n)
let read_int c = Int64.to_int (String.get_int64_be (ints c 1) 0)

(* Bytes with their length before them, as they stand *)
let block c =
  let n = read_int c in
  int n ^ take c n

(* A current state's sections in order, each with its body *)
let sections state =
  let c = cursor (payload state) in
  let rec go acc =
    if left c = 0 then List.rev acc
    else begin
      let name = take c (read_int c) in
      let body = take c (read_int c) in
      go ((name, body) :: acc)
    end
  in
  go []

let of_sections sections =
  wrap ~version:State_codec.format
    (String.concat ""
       (List.concat_map
          (fun (name, body) -> [ int (String.length name); name; int (String.length body); body ])
          sections))

(* The section "fdc" of the first sectioned states, which formats 3-18 hold
   too: the controller that kept no time. No build writes it now
   (State_section.Fdc_timed), so a test that forges one says what it held. *)
type fdc = {
  changed : bool;  (* the disk, since the last read of 0x7FFD *)
  command : int;
  track : int;
  sector : int;
  data : int;
  side : int;
  motor : bool;
  step_out : bool;
  busy : bool;
  drq : bool;
  intrq : bool;
  buffer : string;  (* the sector being moved *)
  position : int;
  side_reg : int;
  drive_reg : int;
}

let fdc_at_power_on =
  { changed = true; command = 0; track = 0; sector = 1; data = 0; side = 0; motor = false;
    step_out = false; busy = false; drq = false; intrq = false; buffer = String.make 512 '\000';
    position = 0; side_reg = 0; drive_reg = 0 }

let fdc_body f =
  let bool b = if b then "\001" else "\000" in
  String.concat ""
    [ bool f.changed; int f.command; int f.track; int f.sector; int f.data; int f.side;
      bool f.motor; bool f.step_out; bool f.busy; bool f.drq; bool f.intrq;
      int (String.length f.buffer); f.buffer; int f.position; int f.side_reg; int f.drive_reg;
      bool false (* a flag nothing read *) ]

(* The state as a build whose controller kept no time wrote it *)
let with_untimed_fdc state f =
  of_sections
    (List.map
       (fun (name, body) -> if name = "fdc-timed" then ("fdc", fdc_body f) else (name, body))
       (sections state))

(* The section "cartridge" of the first sectioned states, which formats 1-18
   hold too: it numbered the mappers. No build writes it now
   (State_section.Cartridge_by_name). *)
let mapper_numbers =
  [ ("plain", 0); ("konami", 1); ("konami-scc", 2); ("ascii8", 3); ("ascii16", 4); ("koei", 5);
    ("ram64", 6); ("neo8", 7); ("neo16", 8); ("scc-cart", 9); ("scc+snatcher", 10);
    ("scc+sd-snatcher", 11); ("scc+expanded", 12) ]

let numbered_cartridge by_name =
  let c = cursor by_name in
  let rom = block c in
  let sram = block c in
  let mapper = take c (read_int c) in
  rom ^ sram ^ int (List.assoc mapper mapper_numbers) ^ rest c

(* [vdp_interrupt]: whether the VDP had asked for an interrupt, one of the six
   flags its fields end with. Nothing ever read it, and it is saved as false
   now, so a test that compares with a state of format 18 says what it held. *)
let v18_payload ?(fdc = fdc_at_power_on) ?(vdp_interrupt = false) state =
  let sections = sections state in
  let body name = List.assoc name sections in
  let part name = cursor (body name) in
  let memory = part "memory" and disk = part "disk" in
  let cartridge = cursor (numbered_cartridge (body "cartridge-by-name")) in
  let fdc = cursor (fdc_body fdc) and ppi = part "ppi" and psg = part "psg" and bdos = part "bdos" in
  let returns = part "slot-returns" and vdp = part "vdp" and rtc = part "rtc" in
  let out = Buffer.create (String.length state) in
  let add = Buffer.add_string out in
  for _ = 1 to 4 do add (block memory) done;  (* RAM and the built-in ROMs *)
  add (block cartridge);
  add (block cartridge);  (* its SRAM *)
  add (block disk);
  add (ints cartridge 5);  (* the mapper, banks 0-3 *)
  let banks_4_5 = ints cartridge 2 in
  add (ints memory 4);  (* the RAM mapper *)
  add (ints psg 16);
  add (take ppi (left ppi - (7 * 8)));  (* the keys *)
  add (ints vdp 1);  (* the frame count *)
  add (rest cartridge);  (* the SRAM bank bit *)
  add (ints bdos 1);  (* the transfer address *)
  add (take rtc (left rtc - (3 * 8)));  (* the latch and the registers *)
  add (ints bdos 1);  (* the console's escape state *)
  add (ints ppi 2);  (* ports A and C *)
  add (rest memory);  (* the secondary slot register *)
  add (int 0);  (* no interface ROM in the cart buffer *)
  add (int (Char.code (take fdc 1).[0]));  (* the disk change latch *)
  add (rest psg);
  let pending = read_int returns in
  add (int pending);
  let secondary =
    List.init pending (fun _ ->
      add (ints returns 2);
      let set = take returns 1 in
      if set = "\001" then set ^ ints returns 1 else set)
  in
  add (rest bdos);  (* the open files *)
  add (rest fdc);
  add (ints ppi 4);  (* the control word and latches *)
  add (body "z80");
  let chip = take vdp (left vdp - (1 + 8)) in
  let flags = String.length chip - 6 in
  add (String.sub chip 0 flags);
  add (if vdp_interrupt then "\001" else "\000");
  add (String.sub chip (flags + 1) 5);
  add (rest ppi);  (* the port C high pins *)
  add (body "cassette");
  add (rest rtc);  (* the clock *)
  add banks_4_5;
  add (rest vdp);  (* the search result *)
  List.iter (fun name -> add (body name)) [ "msx-music"; "scc"; "slot1" ];
  add (rest disk);  (* the disk interface *)
  List.iter add secondary;
  add (body "msx-audio");
  add (body "moonsound");
  Buffer.contents out

(* The state as format 18, the last without sections, had it *)
let v18 state = wrap ~version:State_codec.last_positional (v18_payload state)

(* What each save format up to 18 appends after the one before it, for a
   machine with no MSX-MUSIC ROM, no slot 1 cartridge, no disk interface, no
   inter-slot return pending, no MSX-AUDIO and no Moonsound. Tests that
   forge an older format cut [after v] bytes off the end of [v18_payload];
   state_test checks every [v] against Msx.serialize. [after v] also holds
   for a machine with any of those devices whose blocks all come at or
   before format [v] (an MSX-AUDIO, its BIOS: [after 15]). *)

let appended = function
  | 7 -> 16  (* the RTC's clock anchor and the NEO bank registers *)
  | 8 -> 9  (* the VDP search state *)
  | 9 -> 8 * (1 + 64)  (* the YM2413 latch and its 64 registers *)
  | 10 -> 1 + 8  (* whether MSX-MUSIC is built in, its ROM's length *)
  | 11 -> 8 + (8 * ((5 * 32) + (5 * 3) + 3 + (5 * 3)))  (* the SCC+ mode and the SCC *)
  | 12 -> 8  (* the slot 1 cartridge's tag *)
  | 13 -> 8  (* the disk interface's tag *)
  | 14 -> 1  (* whether an MSX-AUDIO is plugged *)
  | 15 -> 0  (* its ADPCM unit, with one *)
  | 16 -> 0  (* a new slot 1 tag only *)
  | 17 -> 1  (* whether a Moonsound is plugged *)
  | 18 -> 0  (* its wave part, with one *)
  | v -> invalid_arg (Printf.sprintf "Save_formats.appended: format %d" v)

let after v =
  let rec sum f = if f > State_codec.last_positional then 0 else appended f + sum (f + 1) in
  sum (v + 1)
