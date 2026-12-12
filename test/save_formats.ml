(* What each save format appends after the one before it, for a machine
   with no MSX-MUSIC ROM, no slot 1 cartridge, no disk interface, no
   inter-slot return pending, no MSX-AUDIO and no Moonsound. Tests that
   forge an older format cut [after v] bytes off the end of a current
   state; state_test checks every [v] against Msx.serialize. [after v]
   also holds for a machine with any of those devices whose blocks all
   come at or before format [v] (an MSX-AUDIO, its BIOS: [after 15]). *)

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
  let rec sum f = if f > State_codec.format then 0 else appended f + sum (f + 1) in
  sum (v + 1)
