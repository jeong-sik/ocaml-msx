(* Konami's SCC+ sound cartridge: an SCC-I chip and RAM, no ROM. Snatcher and
   SD Snatcher shipped with one. The model follows openMSX 21.0
   src/sound/MSXSCCPlusCart.cc (ported from ocaml-msx #138).

   - RAM is 8KB blocks. A window's mapper register picks a block through its
     low 4 bits; a value the cartridge has no block for reads 0xFF and drops
     writes. Snatcher's cart answers 0-7, SD Snatcher's 8-15, the expanded
     cart (openMSX "scc+") all sixteen.
   - Four 8KB windows at 0x4000-0xBFFF. A write goes, in this order, to the
     mode register (0xBFFE-0xBFFF), to RAM when the window is in RAM mode, to
     the window's mapper register when [addr land 0x1800 = 0x1000], or to the
     SCC while its register window is open.
   - Mode register: bit 5 puts the SCC-I in Plus mode. Bit 4 makes all four
     windows RAM; otherwise bit 0 does window 0, bit 1 window 1, and bits 2
     and 5 together window 2. Window 3 holds the mode register and is never
     RAM by itself.
   - Windows count from 0 at 0x4000; window w's mapper register sits at
     0x5000 + 0x2000 w. The SCC registers show at 0x9800-0x9FFF in
     Compatible mode while window 2's register (0x9000, the third bank's,
     as msx.mli counts Konami banks from 1) has its low six bits set, and
     at 0xB800-0xBFFF in Plus mode while window 3's (0xB000) has bit 7
     set. *)

type kind = Snatcher | Sd_snatcher | Expanded

let block_size = 0x2000
let register_mask = 0x0f
let window_base = 0x4000
let window_end = 0xc000
let mode_register = 0xbfff

let ram_size = function Snatcher | Sd_snatcher -> 0x10000 | Expanded -> 0x20000

(* The register value of the cartridge's first block. *)
let first_register = function Snatcher | Expanded -> 0 | Sd_snatcher -> 8

let plus_mode mode = mode land 0x20 <> 0
let chip_mode mode : Scc.mode = if plus_mode mode then Plus else Compatible

let window a = (a - window_base) / block_size

let ram_window ~mode w =
  mode land 0x10 <> 0
  ||
  match w with
  | 0 -> mode land 0x01 <> 0
  | 1 -> mode land 0x02 <> 0
  | 2 -> mode land 0x24 = 0x24
  | _ -> false

let scc_at ~mode ~banks a =
  if plus_mode mode then banks.(3) land 0x80 <> 0 && a >= 0xb800 && a < 0xc000
  else banks.(2) land 0x3f = 0x3f && a >= 0x9800 && a < 0xa000

let in_windows a = a >= window_base && a < window_end

(* The RAM offset address [a] maps to, or -1 where its block is missing. *)
let ram_offset kind ~banks a =
  let b = (banks.(window a) land register_mask) - first_register kind in
  if b >= 0 && b < ram_size kind / block_size then (b * block_size) + (a land (block_size - 1)) else -1

let read kind ~ram ~banks ~mode scc ~at a =
  if not (in_windows a) then 0xff
  else if scc_at ~mode ~banks a then Scc.read scc ~at a
  else
    let off = ram_offset kind ~banks a in
    if off >= 0 then Char.code (Bytes.get ram off) else 0xff

let write kind ~ram ~banks ~mode scc ~at a v =
  let v = v land 0xff in
  if not (in_windows a) then mode
  else if a lor 1 = mode_register then begin
    Scc.set_mode scc (chip_mode v);
    v
  end
  else begin
    let w = window a in
    if ram_window ~mode w then begin
      let off = ram_offset kind ~banks a in
      if off >= 0 then Bytes.set ram off (Char.chr v)
    end
    else if a land 0x1800 = 0x1000 then banks.(w) <- v
    else if scc_at ~mode ~banks a then Scc.write scc ~at a v;
    mode
  end
