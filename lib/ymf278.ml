(* The YMF278B's wave part as the machine sees it: its registers, its
   memory and the wave headers its slots loaded. See ymf278.mli; the
   behaviour follows openMSX 21.0 src/sound/YMF278.cc and MSXMoonSound.cc
   (GPL, read for behaviour only). *)

let registers = 0x100
let byte_mask = 0xFF
let slots = 24

(* Memory: 4 MB of address space. The Moonsound wires a 2 MB ROM (the
   YRW801) to /MCS0, a 512 KB SRAM to /MCS6 and a 128 KB SRAM to /MCS7;
   /MCS1-5, 8 and 9 stay unconnected (MSXMoonSound.cc). *)
let address_mask = 0x3FFFFF
let rom_size = 0x200000
let chip6_size = 0x80000
let chip7_size = 0x20000
let ram_size = chip6_size + chip7_size
let open_bus = 0xFF

(* Where each chip select answers, by R#2 bit 1 (the datasheet's table, as
   YMF278.cc quotes it). /MCS0 covers the first 2 MB in both modes. A
   select wider than its chip sees the chip repeated, as
   MSXMoonSound.cc's wiring comment has the 128 KB SRAM over 512 KB.
   openMSX's own map differs: 640 KB in a row from 200000h and FFh past
   it, and in mode 1 the 512 KB SRAM whole from 380000h. *)
let mode0_chip6 = 0x200000
let mode0_chip7 = 0x280000
let mode0_chip7_end = 0x300000
let mode1_chip6 = 0x380000
let mode1_chip7 = 0x3A0000
let mode1_chip7_end = 0x3C0000

(* Registers *)
let reg_memory = 0x02 (* bit 0 CPU access to memory, bit 1 memory map, bits 2-4 wave table header *)
let reg_address_high = 0x03
let reg_address_mid = 0x04
let reg_address_low = 0x05
let reg_data = 0x06
let reg_slots = 0x08
let reg_slots_last = 0xF7
let reg_fm_mix = 0xF8
let reg_wave_mix = 0xF9

let access_bit = 0x01
let map_bit = 0x02
let address_high_bits = 0x3F
let device_id = 0x20 (* R#2 bits 7-5 read 001 *)
let device_id_mask = 0x1F
let fm_mix_at_reset = 0x1B (* -9 dB on both sides, as YMF262::reset sets it *)

(* A wave header is 12 bytes: 0-6 the sample (bits 7-6 of byte 0 its
   format, then a 22-bit start, a 16-bit loop and a 16-bit end), 7-11 the
   values of the slot's registers in groups 5-9. Wave numbers from 384 on
   take their header from the table R#2 bits 2-4 name, in 512 KB steps,
   when those bits are not 0. *)
let header_bytes = 12
let kept = 7
let first_register_byte = 7
let first_register_group = 5
let table_waves = 384
let table_step = 0x80000
let wave_high_group = 1
let wave_high_bit = 0x01
let byte_bits = 8

type rom = Bytes.t

let rom_of_bytes b =
  if Bytes.length b <> rom_size then
    Error (Printf.sprintf "a YRW801 ROM is %d bytes, not %d" rom_size (Bytes.length b))
  else Ok (Bytes.copy b)

type t = {
  regs : Bytes.t;
  rom : rom option;
  ram : Bytes.t;  (* /MCS6's 512 KB, then /MCS7's 128 KB *)
  headers : Bytes.t;  (* bytes 0-6 of the header each slot loaded *)
  mutable address : int;  (* the memory address R#6 reaches *)
}

let reg t r = Bytes.get_uint8 t.regs r
let set t r v = Bytes.set_uint8 t.regs r v
let register t r = reg t (r land byte_mask)
let address t = t.address
let has_rom t = Option.is_some t.rom

type place = Rom of int | Ram of int | Nowhere

let place t a =
  let a = a land address_mask in
  if a < rom_size then Rom a
  else if reg t reg_memory land map_bit = 0 then
    if a < mode0_chip7 then Ram (a - mode0_chip6)
    else if a < mode0_chip7_end then Ram (chip6_size + (a land (chip7_size - 1)))
    else Nowhere
  else if a >= mode1_chip6 && a < mode1_chip7 then Ram (a - mode1_chip6)
  else if a >= mode1_chip7 && a < mode1_chip7_end then Ram (chip6_size + (a - mode1_chip7))
  else Nowhere

let memory t a =
  match place t a with
  | Rom a -> (match t.rom with Some rom -> Bytes.get_uint8 rom a | None -> open_bus)
  | Ram a -> Bytes.get_uint8 t.ram a
  | Nowhere -> open_bus

let write_memory t a v = match place t a with Ram a -> Bytes.set_uint8 t.ram a v | Rom _ | Nowhere -> ()
let next_address t = t.address <- (t.address + 1) land address_mask
let cpu_access t = reg t reg_memory land access_bit <> 0
let slot_register group slot = reg_slots + (group * slots) + slot

(* A write to 08h-1Fh loads the slot's header from memory (YMF278.cc
   writeRegDirect case 0): bytes 7-11 overwrite its registers in groups
   5-9, as a read shows. *)
let load_header t slot =
  let wave = ((reg t (slot_register wave_high_group slot) land wave_high_bit) lsl byte_bits) lor reg t (reg_slots + slot) in
  let table = (reg t reg_memory lsr 2) land 7 in
  let base = if wave < table_waves || table = 0 then wave * header_bytes else (table * table_step) + ((wave - table_waves) * header_bytes) in
  for i = 0 to kept - 1 do
    Bytes.set_uint8 t.headers ((slot * kept) + i) (memory t (base + i))
  done;
  for i = first_register_byte to header_bytes - 1 do
    set t (slot_register (first_register_group + i - first_register_byte) slot) (memory t (base + i))
  done

let write t r v =
  let r = r land byte_mask and v = v land byte_mask in
  if r = reg_address_high then set t r (v land address_high_bits)
  else begin
    set t r v;
    if r = reg_address_low then
      t.address <- (reg t reg_address_high lsl 16) lor (reg t reg_address_mid lsl byte_bits) lor v
    else if r = reg_data then begin
      (* "writes are ignored, memAdr is NOT increased" without access *)
      if cpu_access t then begin
        write_memory t t.address v;
        next_address t
      end
    end
    else if r >= reg_slots && r < reg_slots + slots then load_header t (r - reg_slots)
  end

let read t r =
  let r = r land byte_mask in
  if r = reg_memory then (reg t r land device_id_mask) lor device_id
  else if r = reg_data then
    if cpu_access t then begin
      let v = memory t t.address in
      next_address t;
      v
    end
    else open_bus
  else reg t r

(* openMSX YMF278::reset: every register from F7h down to 00h written 0,
   so that each slot loads wave 0's header; F8h 1Bh, F9h 0; the memory
   clear (powerUp). *)
let create ?rom () =
  let t =
    { regs = Bytes.make registers '\000'; rom; ram = Bytes.make ram_size '\000';
      headers = Bytes.make (slots * kept) '\000'; address = 0 }
  in
  for r = reg_slots_last downto 0 do
    write t r 0
  done;
  set t reg_fm_mix fm_mix_at_reset;
  t

let copy t = { t with regs = Bytes.copy t.regs; ram = Bytes.copy t.ram; headers = Bytes.copy t.headers }

let header t slot i = Bytes.get_uint8 t.headers ((slot * kept) + i)
let word t slot i = (header t slot i lsl byte_bits) lor header t slot (i + 1)
let sample_bits t slot = header t slot 0 lsr 6
let sample_start t slot = ((header t slot 0 land address_high_bits) lsl 16) lor word t slot 1
let sample_loop t slot = word t slot 3
let sample_end t slot = word t slot 5

(* --- save state *)

let write_state w t =
  State_codec.put_bytes w t.regs;
  State_codec.put_bytes w t.headers;
  State_codec.put_int w t.address;
  State_codec.put_bytes w (match t.rom with Some rom -> rom | None -> Bytes.empty);
  State_codec.put_bytes w t.ram

let read_state r =
  let regs = State_codec.get_bytes r in
  if Bytes.length regs <> registers then State_codec.fail "invalid Moonsound wave register file";
  if Bytes.get_uint8 regs reg_address_high land lnot address_high_bits <> 0 then
    State_codec.fail "invalid Moonsound memory address register";
  let headers = State_codec.get_bytes r in
  if Bytes.length headers <> slots * kept then State_codec.fail "invalid Moonsound wave headers";
  let address = State_codec.get_int r ~min:0 ~max:address_mask in
  let rom = State_codec.get_bytes r in
  let rom =
    if Bytes.length rom = 0 then None
    else if Bytes.length rom = rom_size then Some rom
    else State_codec.fail "invalid Moonsound ROM"
  in
  let ram = State_codec.get_bytes r in
  if Bytes.length ram <> ram_size then State_codec.fail "invalid Moonsound sample RAM";
  { regs; rom; ram; headers; address }
