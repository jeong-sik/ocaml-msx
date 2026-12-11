(* FM-PAC (Panasoft SW-M004): a YM2413 like MSX-MUSIC's, a ROM in 16KB banks
   and the PAC's 8190 bytes of battery-backed SRAM on one cartridge. The
   model follows openMSX 21.0 src/sound/MSXFmPac.cc. In page 1
   (0x4000-0x7FFF) of its slot, [read] and [write] taking the address in
   that page:

   - 0x7FF4 and 0x7FF5 take the YM2413's register number and data. The
     enable register does not gate them.
   - 0x7FF6 keeps bits 0 and 4 of what is written and reads back. Bit 0
     lets ports 0x7C and 0x7D reach the YM2413 as well. Bit 4 clears both
     SRAM registers, closing the SRAM, and makes them ignore writes.
   - 0x7FF7 keeps bits 0-1, the ROM bank, and reads back.
   - 0x5FFE and 0x5FFF are the PAC's registers: 0x4D and 0x69 open the
     SRAM at 0x4000-0x5FFD. While it is open the registers read back and
     0x6000-0x7FFF reads 0xFF (0x7FF6 and 0x7FF7 still read back);
     while it is closed the page reads the ROM bank.
   - Reset: enable 0, bank 0, both registers 0.

   The ROM is the caller's: Panasoft's FM-BIOS is copyrighted and is not
   in this repository. The real one is 64KB, four banks, with "PAC2OPLL"
   at 0x4018 where software looks for an FM-BIOS. *)

let page_mask = 0x3fff
let bank_size = 0x4000
let rom_max = 0x10000
let reg_a = 0x1ffe
let reg_b = 0x1fff
let latch_at = 0x3ff4
let data_at = 0x3ff5
let enable_at = 0x3ff6
let bank_at = 0x3ff7
let enable_mask = 0x11
let ports_bit = 0x01
let lock_bit = 0x10
let bank_mask = 0x03

type t = {
  rom : Bytes.t;
  sram : Bytes.t;
  mutable a : int;  (** 0x5FFE *)
  mutable b : int;  (** 0x5FFF *)
  mutable enable : int;
  mutable bank : int;
  opll : int array;  (** the YM2413's 64 registers, at {!Ym2413.canonical} *)
  mutable latch : int;  (** the register number last taken *)
}

let check_rom rom =
  let n = Bytes.length rom in
  if n < bank_size || n > rom_max || n land (n - 1) <> 0 then
    Error (Printf.sprintf "FM-PAC ROM is %d bytes; it takes 16KB, 32KB or 64KB" n)
  else Ok ()

let create ?sram rom =
  let sram = match sram with Some s -> s | None -> Pac.blank_sram () in
  if Bytes.length sram <> Pac.sram_size then invalid_arg "Fmpac.create: SRAM is not 8190 bytes";
  Result.map
    (fun () ->
      { rom = Bytes.of_string (Bytes.to_string rom);
        sram;
        a = 0;
        b = 0;
        enable = 0;
        bank = 0;
        opll = Array.make Ym2413.registers 0;
        latch = 0 })
    (check_rom rom)

let sram_open t = Pac.unlocks t.a t.b
let ports_enabled t = t.enable land ports_bit <> 0
let sram t = t.sram
let registers t = t.opll
let latch t = t.latch
let set_latch t v = t.latch <- v land 0xff

(* A shorter image repeats over the 64KB the banks address: this core's
   choice; openMSX reads past it. *)
let rom_byte t off =
  Char.code (Bytes.get t.rom (((t.bank * bank_size) + off) land (Bytes.length t.rom - 1)))

let read t addr =
  let off = addr land page_mask in
  if off = enable_at then t.enable
  else if off = bank_at then t.bank
  else if not (sram_open t) then rom_byte t off
  else if off < Pac.sram_size then Char.code (Bytes.get t.sram off)
  else if off = reg_a then t.a
  else if off = reg_b then t.b
  else 0xff

let write t addr v =
  let off = addr land page_mask and v = v land 0xff in
  if off = reg_a then (if t.enable land lock_bit = 0 then t.a <- v)
  else if off = reg_b then (if t.enable land lock_bit = 0 then t.b <- v)
  else if off = latch_at then set_latch t v
  else if off = data_at then invalid_arg "Fmpac.write: 0x7FF5 is the machine's to route"
  else if off = enable_at then begin
    t.enable <- v land enable_mask;
    if t.enable land lock_bit <> 0 then begin
      t.a <- 0;
      t.b <- 0
    end
  end
  else if off = bank_at then t.bank <- v land bank_mask
  else if sram_open t && off < Pac.sram_size then Bytes.set t.sram off (Char.chr v)

let is_data addr = addr land page_mask = data_at
let set_register t r v = t.opll.(r) <- v land 0xff

let write_state w t =
  State_codec.put_bytes w t.rom;
  State_codec.put_bytes w t.sram;
  State_codec.put_int w t.a;
  State_codec.put_int w t.b;
  State_codec.put_int w t.enable;
  State_codec.put_int w t.bank;
  State_codec.put_int w t.latch;
  State_codec.put_int_array w t.opll

let read_state r =
  let rom = State_codec.get_bytes r in
  (match check_rom rom with Ok () -> () | Error e -> State_codec.fail ("invalid saved FM-PAC: " ^ e));
  let sram = Pac.read_sram r in
  let a = State_codec.get_int r ~min:0 ~max:255 in
  let b = State_codec.get_int r ~min:0 ~max:255 in
  let enable = State_codec.get_int r ~min:0 ~max:enable_mask in
  if enable land lnot enable_mask <> 0 then State_codec.fail "invalid saved FM-PAC enable";
  if enable land lock_bit <> 0 && (a <> 0 || b <> 0) then
    State_codec.fail "invalid saved FM-PAC: SRAM registers set while locked";
  let bank = State_codec.get_int r ~min:0 ~max:bank_mask in
  let latch = State_codec.get_int r ~min:0 ~max:255 in
  let opll = Array.make Ym2413.registers 0 in
  State_codec.fill_int_array r ~min:0 ~max:255 opll;
  { rom; sram; a; b; enable; bank; opll; latch }
