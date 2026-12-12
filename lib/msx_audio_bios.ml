(* A Panasonic FS-CA1's memory. See msx_audio_bios.mli; openMSX 21.0
   PanasonicAudioPeriphery is the reference for behaviour. *)

let bank_size = 0x8000
let banks = 4
let rom_size = banks * bank_size
let window_mask = bank_size - 1  (* the low 15 bits of a CPU address *)
let page_mask = 0x3FFF
let ram_from = 0x3000
let ram_size = 0x1000
let bank_register = 0x7FFE
let ports_register = 0x7FFF
let bank_bits = banks - 1
let ports_c0 = 0x01
let ports_c2 = 0x02
let ports_bits = ports_c0 lor ports_c2
let ram_power_on = '\xff'

type t = { rom : Bytes.t; ram : Bytes.t; mutable bank : int; mutable ports : int }

let create rom =
  if Bytes.length rom <> rom_size then
    Error (Printf.sprintf "the MSX-AUDIO BIOS ROM is %d bytes, not %d" (Bytes.length rom) rom_size)
  else Ok { rom = Bytes.copy rom; ram = Bytes.make ram_size ram_power_on; bank = 0; ports = 0 }

(* The RAM offset of a 15-bit address, when bank 0 shows the RAM there. *)
let ram_offset t a =
  let a = a land page_mask in
  if t.bank = 0 && a >= ram_from then Some (a - ram_from) else None

let read t a =
  let a = a land window_mask in
  match ram_offset t a with
  | Some o -> Bytes.get_uint8 t.ram o
  | None -> Bytes.get_uint8 t.rom ((t.bank * bank_size) + a)

let write t a v =
  let a = a land window_mask and v = v land 0xFF in
  if a = bank_register then t.bank <- v land bank_bits
  else if a = ports_register then t.ports <- v land ports_bits;
  match ram_offset t a with Some o -> Bytes.set_uint8 t.ram o v | None -> ()

let c0_ports t = t.ports land ports_c0 <> 0
let c2_ports t = t.ports land ports_c2 <> 0

let write_state w t =
  State_codec.put_bytes w t.rom;
  State_codec.put_bytes w t.ram;
  State_codec.put_int w t.bank;
  State_codec.put_int w t.ports

let read_state r =
  let rom = State_codec.get_bytes r in
  let ram = State_codec.get_bytes r in
  if Bytes.length rom <> rom_size then State_codec.fail "invalid MSX-AUDIO BIOS ROM size";
  if Bytes.length ram <> ram_size then State_codec.fail "invalid MSX-AUDIO BIOS RAM size";
  let bank = State_codec.get_int r ~min:0 ~max:bank_bits in
  let ports = State_codec.get_int r ~min:0 ~max:ports_bits in
  { rom; ram; bank; ports }
