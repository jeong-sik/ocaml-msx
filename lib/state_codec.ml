exception Invalid_state of string
let fail message = raise (Invalid_state message)
type writer = Buffer.t
type reader = { input : string; mutable pos : int; limit : int; version : int }
(* v1: before ocaml-msx #38 (no rtc_mode/rtc_regs/cart_is_disk_rom/disk_changed).
   v2: ocaml-msx #38..#45 layout. v3: appends the WD2793 drive block
   (ocaml-msx #46). v4: appends the i8255 control word and latches. v5:
   appends the cassette image and tape position. v6: appends the RTC
   clock (test register, fraction of a second, last counted tick); see
   Msx.serialize. v7: appends two more bank registers, the NEO regions
   at 0x8000 and 0xA000. v8 appends the VDP search result. v9 appends
   MSX-MUSIC's YM2413 address latch and 64 registers. v10 appends whether
   MSX-MUSIC is built in and its ROM. v11 appends the SCC+ mode register and
   the SCC, and allows the sound cartridges' mapper codes 9-12. v12 appends
   the cartridge in slot 1: none, a PAC or an FM-PAC. v13 moves the disk
   interface to slot 3-3 and appends it (none, the stub, a real ROM, or the
   stub still in the slot 2 buffer of a restored older state) and the
   secondary slot each pending inter-slot return puts back. v14 appends the
   MSX-AUDIO's Y8950, when one is plugged. v15 appends that Y8950's ADPCM
   unit: its registers, its playback and its 256KB of sample memory. v16
   lets slot 1 hold the MSX-AUDIO BIOS (tag 3: ROM, RAM, bank, ports). v17
   appends whether a Moonsound is plugged and its FM part: 512 registers,
   latch, status, mask, NEW2 signal, busy time and two timers. v18
   follows that FM part with its wave part: latch, load time, 256
   registers, the 24 slots' headers, memory address, ROM and 640KB of
   sample RAM. v19 is named sections (State_section): the layouts above are
   frozen, and only read. *)
let last_positional = 18
let format = 19
let magic_prefix = "OCAML-MSX\000"
let magic_of version = magic_prefix ^ String.make 1 (Char.chr version)
let magic = magic_of 2
let writer () = Buffer.create 1024
let put_int w n =
  let b = Bytes.create 8 in
  Bytes.set_int64_be b 0 (Int64.of_int n);
  Buffer.add_bytes w b
let put_bool w b = Buffer.add_char w (if b then '\001' else '\000')
let put_bytes w b = put_int w (Bytes.length b); Buffer.add_bytes w b
let put_writer w body = put_int w (Buffer.length body); Buffer.add_buffer w body
let put_int_array w a = Array.iter (put_int w) a
let finish w =
  let payload = Buffer.contents w in
  magic_of format ^ Digest.string payload ^ payload
let reader input =
  let start = String.length magic + 16 in
  if String.length input < start then fail "unsupported or truncated MSX state header";
  let head = String.sub input 0 (String.length magic) in
  let version =
    if String.sub head 0 (String.length magic_prefix) <> magic_prefix then
      fail "unsupported or truncated MSX state header"
    else
      let v = Char.code head.[String.length magic_prefix] in
      if v >= 1 && v <= format then v
      else fail (Printf.sprintf "MSX state saved as format %d; this build reads formats 1-%d" v format)
  in
  let payload = String.sub input start (String.length input - start) in
  if String.sub input (String.length magic) 16 <> Digest.string payload then
    fail "MSX state checksum mismatch";
  { input; pos = start; limit = String.length input; version }
let version r = r.version
let reader_with_current_v1_layout input =
  let r = reader input in
  if r.version = 1 then { r with version = 2 } else r
let remaining r = r.limit - r.pos
let take r n =
  if n < 0 || n > remaining r then fail "truncated MSX state";
  let pos = r.pos in r.pos <- pos + n; pos
let get_int r ~min ~max =
  let p = take r 8 in
  let n = String.get_int64_be r.input p in
  if n < Int64.of_int min || n > Int64.of_int max then fail "MSX state integer out of range";
  Int64.to_int n
let get_bool r =
  match r.input.[take r 1] with
  | '\000' -> false | '\001' -> true | _ -> fail "invalid MSX state boolean"
let get_bytes r =
  let n = get_int r ~min:0 ~max:(remaining r) in
  let p = take r n in Bytes.of_string (String.sub r.input p n)
let get_reader r =
  let n = get_int r ~min:0 ~max:(remaining r) in
  let pos = take r n in
  { r with pos; limit = pos + n }
let fill_int_array r ~min ~max a =
  Array.iteri (fun i _ -> a.(i) <- get_int r ~min ~max) a
let end_of_input r = if remaining r <> 0 then fail "trailing data in MSX state"
