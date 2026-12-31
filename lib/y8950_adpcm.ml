(* The Y8950's ADPCM unit. See y8950_adpcm.mli. Playback, register 07h
   and the data port 0Fh come from Yamaha's documents, cited where they
   are used, with openMSX 21.0 run only as a black-box output oracle
   (test/y8950/adpcm_openmsx.txt). The rest follows openMSX 21.0
   src/sound/Y8950Adpcm.cc as read for behaviour. *)

let ram_size = 0x40000
let tick_cycles = 72

type flag = Eos | Buf_rdy | Pcm_bsy
type flags = { set : flag -> unit; reset : flag -> unit }

let no_flags = { set = ignore; reset = ignore }

(* Register 07h *)
let r7_reset = 0x01
let r7_sp_off = 0x08
let r7_repeat = 0x10
let r7_memory = 0x20
let r7_rec = 0x40
let r7_start = 0x80
let r7_mode = 0xE0

(* Register 08h *)
let r8_rom = 0x01
let r8_64k = 0x02
let mask_256k = 0x3FFFF
let mask_64k = 0xFFFF

let reg_control = 0x07
let reg_memory_config = 0x08
let reg_start_low = 0x09
let reg_start_high = 0x0A
let reg_stop_low = 0x0B
let reg_stop_high = 0x0C
let reg_data = 0x0F
let reg_delta_low = 0x10
let reg_delta_high = 0x11
let reg_envelope = 0x12
let reg_output_low = 0x13

(* An address register's low byte is nibble bits 3-10, its high byte bits
   11-18; stop keeps bits 0-2 at 7 from reset, so it names the last nibble
   of its four bytes. *)
let low_shift = 3
let high_shift = 11
let address_bits = 19
let set_low a v = (a land lnot (0xFF lsl low_shift)) lor (v lsl low_shift)
let set_high a v = (a land ((1 lsl high_shift) - 1)) lor (v lsl high_shift)
let stop_reset = 7

let step_bits = 16
let step_one = 1 lsl step_bits
let delta_max = 0xFFFF

(* The decoder's step size, from 0x7F to 0x6000; playback starts at the
   smallest. *)
let diff_min = 0x7F
let diff_max = 0x6000

(* A decoded level is a 16-bit sample. *)
let level_min = -32768
let level_max = 32767

let envelope_reset = 0xFF

(* Memory read mode gives two dummy bytes before the data. *)
let dummy_reads = 2

(* The output is the level times the envelope; a sample keeps its top
   bits: -2048..2047 for a full-scale level at envelope 255 while DELTA-N
   holds. A DELTA-N lowered in the middle of a nibble lets the ramp run
   past its target, as in openMSX. *)
let output_shift = 12
let byte_bits = 8

type t = {
  ram : Bytes.t;
  mutable tick : int;  (* the last step run *)
  mutable start : int;
  mutable stop : int;
  mutable addr_mask : int;  (* of byte addresses *)
  mutable rom : bool;
  mutable envelope : int;
  mutable delta : int;
  mutable control : int;  (* 07h as the unit has it: RESET and the end clear it *)
  mutable data_reg : int;  (* the last byte written to 0Fh *)
  mutable dummies : int;  (* dummy reads left in memory read mode *)
  (* playback *)
  mutable ptr : int;  (* the next nibble *)
  mutable step : int;  (* 0..65536 *)
  mutable decoded : int;  (* the last decoded level *)
  mutable output : int;
  mutable diff : int;
  mutable leveling : int;  (* the level the output moves to *)
  mutable output_step : int;  (* what the output moves each step *)
  mutable byte : int;  (* the byte whose nibbles play *)
  mutable level : int;  (* the last step's output, scaled down *)
}

let playing t = t.control land (r7_start lor r7_rec) = r7_start
let envelope_step t = (t.envelope * t.delta) asr step_bits

let restart t =
  t.ptr <- t.start;
  t.step <- step_one - t.delta;
  t.decoded <- 0;
  t.output <- 0;
  t.diff <- diff_min;
  t.leveling <- 0;
  t.output_step <- 0;
  t.byte <- 0

let create () =
  let t =
    { ram = Bytes.make ram_size '\xff'; tick = 0; start = 0; stop = stop_reset;
      addr_mask = mask_256k; rom = false; envelope = envelope_reset; delta = 0;
      control = 0; data_reg = 0; dummies = 0; ptr = 0; step = 0; decoded = 0;
      output = 0; diff = diff_min; leveling = 0; output_step = 0; byte = 0; level = 0 }
  in
  restart t;
  t

let copy t = { t with ram = Bytes.copy t.ram }

let byte_address t ptr = (ptr lsr 1) land t.addr_mask

let read_memory t ptr =
  let a = byte_address t ptr in
  if t.rom || a >= ram_size then 0 else Bytes.get_uint8 t.ram a

let write_memory t ptr v =
  let a = byte_address t ptr in
  if a < ram_size && not t.rom then Bytes.set_uint8 t.ram a v

(* A nibble's step: its sign and size in eighths of [diff], and [diff]'s
   growth in 64ths. *)
let step_size = [| 1; 3; 5; 7; 9; 11; 13; 15; -1; -3; -5; -7; -9; -11; -13; -15 |]
let diff_growth = [| 57; 57; 57; 57; 77; 102; 128; 153; 57; 57; 57; 57; 77; 102; 128; 153 |]

let clamp lo hi v = if v < lo then lo else if v > hi then hi else v

let nibble t flags =
  if t.ptr land 1 = 0 then begin
    if t.control land r7_memory <> 0 then t.byte <- read_memory t t.ptr
    else begin
      t.byte <- t.data_reg;
      flags.set Buf_rdy
    end;
    t.byte lsr 4
  end
  else t.byte land 0x0F

(* Playback. The Y8950's ADPCM unit is the one Yamaha documents for the
   YM2608 (OPNA Application Manual, English translation of the Japanese
   edition, chapter 5 "ADPCM sound source part", pp. 43-56): the YM2608's
   ADPCM registers 00h-0Bh are the Y8950's 07h-12h, with the same bits and
   status flags (Y8950 data sheet, Nippon Gakki 1986-08, p. 7, section 6
   "Address map").

   The decoder (manual p. 44, "[Reference] Algorithm of ADPCM", item 5
   and Table 5-1; p. 45, item B): nibble L4 L3 L2 L1 moves the level by
   (1 - 2 L4)(L3 + L2/2 + L1/4 + 1/8) times the step size, then scales the
   step size by Table 5-1's rate f, kept between 127 and 24576; level and
   step size start at 0 and 127. [step_size] is the first factor in
   eighths, [diff_growth] f in 64ths; both products round toward zero. *)
let eighths = 8
let sixty_fourths = 64

let decode t n =
  t.decoded <- clamp level_min level_max (t.decoded + (step_size.(n) * t.diff / eighths));
  t.diff <- clamp diff_min diff_max (t.diff * diff_growth.(n) / sixty_fourths)

(* DELTA-N (manual p. 49, "DELTA-N L/H") is the sample rate in 2^16ths
   of the chip's, and with it the coefficient by which the output
   interpolates linearly between samples at the chip's rate (p. 4: "Linear
   interpolation rate 55.5kHz", the YM2608's rate). Each chip sample adds
   DELTA-N to [step]; a carry takes the next nibble.

   The manual says no more. Here the output moves from one [leveling] to
   the next, each the midpoint of the last two decoded levels, by [span] x
   ((envelope x DELTA-N) >> 16) a sample, starting at the carry from the
   fraction left in [step]. That form and its rounding are fitted to
   openMSX 21.0's output for test/y8950/adpcm_events.txt, which it matches
   sample for sample; no Yamaha document gives them. [output] is the level
   times ENVELOPE CONTROL (12h; the manual's level control, p. 49: "256
   steps" from no sound (00) to maximum volume (FF)). *)
let midpoint a b = (a + b) / 2

let ramp t ~before =
  let target = midpoint before t.decoded in
  let span = target - t.leveling in
  t.output <- (t.leveling * t.envelope) + (span * ((t.envelope * t.step) asr step_bits));
  t.output_step <- span * envelope_step t;
  t.leveling <- target

(* The memory plays from start to the nibble at stop, which sets end of
   sample (manual p. 52, STATUS1 D2 "EOS"); with REPEAT (07h D4) the same
   addresses play again from start. Without it the unit stops: its copy of
   07h clears, and PCM BSY stays as the last write to 07h left it. *)
let end_of_sample t flags =
  flags.set Eos;
  if t.control land r7_repeat <> 0 then restart t else t.control <- 0

(* With the CPU's bytes the pointer has no address to count: it only
   tells a byte's high nibble (0) from its low one (1). *)
let low_nibble = 1

let take_nibble t flags =
  let p = t.ptr in
  let before = t.decoded in
  decode t (nibble t flags);
  ramp t ~before;
  if t.control land r7_memory <> 0 then begin
    t.ptr <- p + 1;
    if p >= t.stop then end_of_sample t flags
  end
  else t.ptr <- (p + 1) land low_nibble

(* SP-OFF (07h D3) turns the speaker off: the step plays, its sample is
   silent. *)
let play_step t flags =
  t.step <- t.step + t.delta;
  if t.step >= step_one then begin
    t.step <- t.step - step_one;
    take_nibble t flags
  end
  else t.output <- t.output + t.output_step;
  t.level <- (if t.control land r7_sp_off <> 0 then 0 else t.output asr output_shift)

let sync t ~at flags =
  let target = at / tick_cycles in
  while t.tick < target && playing t do
    t.tick <- t.tick + 1;
    play_step t flags
  done;
  if t.tick < target then begin
    t.tick <- target;
    t.level <- 0
  end

(* Register 07h (manual p. 46, "Control register 1": START, REC, MEM
   DATA, REPEAT, SP OFF, RESET, the bits of the Y8950's 07h). PCM BSY
   follows START as written (p. 52, STATUS1 D5, "1 while executing ADPCM
   voice synthesis"). RESET (D0) stops the unit, "returns to the initial
   state": its copy of 07h clears. START (D7) starts playback, from start
   with MEM DATA, else from the CPU's next byte. MEM DATA (D5) puts the
   pointer at start and refills the port's two-byte read buffer, which a
   read gives first as two dummy bytes (p. 53, "RAM/ROM-READ": "dummy read
   of the first amount twice"); without START the port waits for the
   CPU's first byte, so buffer ready sets. Without MEM DATA the pointer
   has no address and rests at 0. *)
let write_control t flags v =
  if v land r7_start <> 0 then flags.set Pcm_bsy else flags.reset Pcm_bsy;
  t.control <- (if v land r7_reset <> 0 then 0 else v);
  if t.control land r7_start <> 0 then restart t;
  if t.control land r7_memory <> 0 then begin
    t.ptr <- t.start;
    t.dummies <- dummy_reads;
    if t.control land r7_start = 0 then flags.set Buf_rdy
  end
  else t.ptr <- 0

let memory_write = r7_memory lor r7_rec
let mode t = t.control land r7_mode
let byte_nibbles = 2

(* 0Fh written (manual p. 49, "ADPCM data", and the sequences
   "RAM-WRITE", p. 53, and "Voice synthesis (CPU->OPNA)", p. 55). In
   memory write mode the byte goes to the memory and sets buffer ready
   (p. 52, STATUS1 D3); the byte at stop sets end of sample (D2) and the
   next byte goes to start; with start past stop the memory takes nothing.
   A write leaves no dummy byte to read. While the unit plays the CPU's
   bytes, the byte waits for the unit, and buffer ready clears until the
   unit takes it. *)
let write_memory_data t flags v =
  if t.ptr <= t.stop then begin
    write_memory t t.ptr v;
    t.ptr <- t.ptr + byte_nibbles;
    flags.set Buf_rdy;
    if t.ptr > t.stop then begin
      flags.set Eos;
      t.ptr <- t.start
    end
  end

let write_data t flags v =
  t.data_reg <- v;
  if mode t = memory_write then begin
    t.dummies <- 0;
    write_memory_data t flags v
  end
  else if mode t = r7_start then flags.reset Buf_rdy

let write t ~at flags r v =
  sync t ~at flags;
  if r = reg_control then write_control t flags v
  else if r = reg_memory_config then begin
    t.rom <- v land r8_rom <> 0;
    t.addr_mask <- (if v land r8_64k <> 0 then mask_64k else mask_256k)
  end
  else if r = reg_start_low then t.start <- set_low t.start v
  else if r = reg_start_high then t.start <- set_high t.start v
  else if r = reg_stop_low then t.stop <- set_low t.stop v
  else if r = reg_stop_high then t.stop <- set_high t.stop v
  else if r = reg_data then write_data t flags v
  else if r = reg_delta_low then t.delta <- (t.delta land 0xFF00) lor v
  else if r = reg_delta_high then t.delta <- (t.delta land 0x00FF) lor (v lsl byte_bits)
  else if r = reg_envelope then t.envelope <- v

(* 0Fh read in memory read mode (manual p. 53, "RAM/ROM-READ"): the two
   dummy bytes, then the memory from start, each read setting buffer
   ready; past stop a read gives 0 and sets end of sample. Other modes
   read 0. *)
let read_data t ~at flags =
  sync t ~at flags;
  if mode t <> r7_memory then 0
  else if t.dummies > 0 then begin
    t.dummies <- t.dummies - 1;
    flags.set Buf_rdy;
    t.data_reg
  end
  else if t.ptr <= t.stop then begin
    let v = read_memory t t.ptr in
    t.ptr <- t.ptr + byte_nibbles;
    flags.set Buf_rdy;
    v
  end
  else begin
    flags.set Eos;
    0
  end

let read_output t ~at flags r =
  sync t ~at flags;
  let shift = if r = reg_output_low then byte_bits else 2 * byte_bits in
  (t.output asr shift) land 0xFF

let buffer_ready_on_flag_write t =
  let mode = t.control land r7_mode in
  mode land lnot r7_rec = r7_memory || mode = 0

(* The step after which playback has taken [n] more nibbles: the first [j]
   with [step + j delta >= n 65536], at least the next step. *)
let steps_to_nibble t n =
  let need = (n * step_one) - t.step in
  if need <= 0 then Some 1
  else if t.delta = 0 then None
  else Some (max 1 ((need + t.delta - 1) / t.delta))

let next_flag t =
  if not (playing t) then None
  else
    let flag, n =
      if t.control land r7_memory <> 0 then (Eos, if t.ptr <= t.stop then t.stop - t.ptr + 1 else 1)
      else (Buf_rdy, if t.ptr land 1 = 0 then 1 else 2)
    in
    Option.map (fun j -> (flag, (t.tick + j) * tick_cycles)) (steps_to_nibble t n)

let level t = t.level

let write_state w t =
  List.iter (State_codec.put_int w)
    [ t.tick; t.start; t.stop; t.addr_mask; t.envelope; t.delta; t.control; t.data_reg;
      t.dummies; t.ptr; t.step; t.decoded; t.output; t.diff; t.leveling; t.output_step;
      t.byte; t.level ];
  State_codec.put_bool w t.rom;
  State_codec.put_bytes w t.ram

let read_state r ~at =
  let t = create () in
  let get ~min ~max = State_codec.get_int r ~min ~max in
  let address_max = (1 lsl address_bits) - 1 in
  (* the unit never runs ahead of the machine *)
  t.tick <- get ~min:0 ~max:(at / tick_cycles);
  t.start <- get ~min:0 ~max:address_max;
  t.stop <- get ~min:0 ~max:address_max;
  t.addr_mask <- get ~min:mask_64k ~max:mask_256k;
  if t.addr_mask <> mask_64k && t.addr_mask <> mask_256k then State_codec.fail "invalid ADPCM address mask";
  t.envelope <- get ~min:0 ~max:0xFF;
  t.delta <- get ~min:0 ~max:delta_max;
  t.control <- get ~min:0 ~max:0xFF;
  t.data_reg <- get ~min:0 ~max:0xFF;
  t.dummies <- get ~min:0 ~max:dummy_reads;
  (* a write past stop leaves the pointer two nibbles on *)
  t.ptr <- get ~min:0 ~max:(address_max + 2);
  t.step <- get ~min:0 ~max:step_one;
  t.decoded <- get ~min:level_min ~max:level_max;
  t.output <- get ~min:min_int ~max:max_int;
  t.diff <- get ~min:diff_min ~max:diff_max;
  t.leveling <- get ~min:level_min ~max:level_max;
  t.output_step <- get ~min:min_int ~max:max_int;
  t.byte <- get ~min:0 ~max:0xFF;
  t.level <- get ~min:min_int ~max:max_int;
  t.rom <- State_codec.get_bool r;
  let ram = State_codec.get_bytes r in
  if Bytes.length ram <> ram_size then State_codec.fail "invalid ADPCM memory size";
  Bytes.blit ram 0 t.ram 0 ram_size;
  t
