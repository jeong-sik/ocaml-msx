(* The Y8950 as the machine sees it. See y8950.mli; the behaviour follows
   openMSX 21.0 src/sound/Y8950.cc, MSXAudio.cc, Y8950Periphery.cc and
   EmuTimer.cc. *)

let registers = 0x100

(* Register 04h: IRQ reset, the four flag masks and the two timer starts *)
let reg_flags = 0x04
let irq_reset_bit = 0x80
let start_t1 = 0x01
let start_t2 = 0x02

(* Status bits (openMSX Y8950.hh) *)
let status_irq = 0x80
let status_t1 = 0x40
let status_t2 = 0x20
let status_eos = 0x10
let status_buf_rdy = 0x08
let status_pcm_bsy = 0x01
let flags = status_t1 lor status_t2 lor status_eos lor status_buf_rdy  (* 0x78 *)

(* Bits 1 and 2 read 1 on a Y8950 (openMSX Y8950::peekStatus). A status
   read always shows them, the IRQ bit and PCM BSY. *)
let status_id = 0x06
let status_unmasked = status_irq lor status_pcm_bsy lor status_id

(* Registers 07h-12h belong to the ADPCM unit ({!Y8950_adpcm}). *)
let reg_adpcm_first = 0x07
let reg_adpcm_last = 0x12

let reg_timer1 = 0x02
let reg_timer2 = 0x03
let reg_keyboard_in = 0x05
let reg_dac_low = 0x16
let reg_dac_exponent = 0x17
let reg_io_control = 0x18
let reg_io_data = 0x19

(* The ADPCM unit's data registers: 0Fh its data, 13h and 14h its output;
   1Ah (the A/D converter) reads 0xFF (openMSX Y8950Adpcm::peekReg). *)
let reg_adpcm_data = 0x0F
let reg_adpcm_out_low = 0x13
let reg_adpcm_out_high = 0x14
let reg_pcm_data = 0x1A
let no_ad_converter = 0xFF

(* No music keyboard is plugged into the connector (openMSX
   Y8950KeyboardConnector with nothing plugged). *)
let no_keyboard = 0xFF

(* The cartridge around the chip, which wires its four I/O pins. *)
type periphery = Music_module | Panasonic

(* Pin 3 gates the chip's sound. On a Philips Music Module (openMSX
   MusicModulePeriphery) a high pin lets it out, and pins read as inputs
   give pin 3 1 and the others 0. On a Panasonic FS-CA1 (openMSX
   PanasonicAudioPeriphery) a low pin lets it out, and every input reads
   0: pin 2 is the switch that starts the BIOS's own software, off here.
   The high nibble of 19h reads 1s. *)
let io_input = function Music_module -> 0x08 | Panasonic -> 0x00
let io_high = 0xF0
let io_sound_pin = 0x08

let output_enabled periphery io_control io_data =
  let pin = ((io_control land io_data) lor (lnot io_control land io_input periphery)) land io_sound_pin in
  match periphery with Music_module -> pin <> 0 | Panasonic -> pin = 0

(* openMSX EmuTimer::createOPL3_1 / _2 at the Z80's clock: 72 x 4 and
   72 x 16 clocks a count. A count of 256 - value runs to the overflow. *)
let timer1_period = 288
let timer2_period = 1152
let timer_range = 256

type timer = {
  flag : int;
  period : int;  (* T-states a count *)
  value_reg : int;
  start_bit : int;  (* in R#4; set, the timer runs *)
  mutable next : int;  (* T-state of the next overflow while running *)
}

type t = {
  regs : Bytes.t;
  mutable latch : int;
  mutable status : int;
  mutable mask : int;  (* flags that raise the IRQ: ~R#4 & 0x78 *)
  t1 : timer;
  t2 : timer;
  periphery : periphery;
  mutable adpcm : Y8950_adpcm.t;
  mutable irq_from : int;
}

let reg t r = Bytes.get_uint8 t.regs r
let register t r = reg t (r land 0xFF)
let register_file t = t.regs
let latch t = t.latch
let irq_from t = t.irq_from

let new_timer ~flag ~period ~value_reg ~start_bit = { flag; period; value_reg; start_bit; next = 0 }

let count t timer = timer_range - reg t timer.value_reg
let running t timer = reg t reg_flags land timer.start_bit <> 0

let status_bit : Y8950_adpcm.flag -> int = function
  | Eos -> status_eos
  | Buf_rdy -> status_buf_rdy
  | Pcm_bsy -> status_pcm_bsy

(* The line goes low at the first overflow of a running timer, or the
   first flag the ADPCM unit sets, whose flag is unmasked, unless it is low
   already. *)
let update_irq t =
  t.irq_from <-
    (if t.status land status_irq <> 0 then 0
     else
       let due timer =
         if running t timer && timer.flag land t.mask <> 0 then timer.next else max_int
       in
       let adpcm =
         match Y8950_adpcm.next_flag t.adpcm with
         | Some (flag, at) when status_bit flag land t.mask <> 0 -> at
         | Some _ | None -> max_int
       in
       min (min (due t.t1) (due t.t2)) adpcm)

(* openMSX Y8950::setStatus / resetStatus / changeStatusMask *)
let set_status t f =
  t.status <- t.status lor f;
  if t.status land t.mask <> 0 then t.status <- t.status lor status_irq

let reset_status t f =
  t.status <- t.status land lnot f;
  if t.status land t.mask = 0 then t.status <- t.status land lnot status_irq

(* The ADPCM unit's flags go into [status]. *)
let adpcm_flags t : Y8950_adpcm.flags =
  { set = (fun f -> set_status t (status_bit f)); reset = (fun f -> reset_status t (status_bit f)) }

let change_mask t m =
  t.mask <- m;
  t.status <- t.status land (status_unmasked lor m);
  if t.status land t.mask <> 0 then t.status <- t.status lor status_irq
  else t.status <- t.status land lnot status_irq

(* Overflows up to and including T-state [at]. Every overflow from the
   last one on takes the value register as it stands: a write to it comes
   after a [sync] to its own T-state. *)
let sync_timer t timer ~at =
  if running t timer && timer.next <= at then begin
    let p = count t timer * timer.period in
    timer.next <- timer.next + (((at - timer.next) / p) + 1) * p;
    set_status t timer.flag
  end

let sync t ~at =
  sync_timer t t.t1 ~at;
  sync_timer t t.t2 ~at;
  Y8950_adpcm.sync t.adpcm ~at (adpcm_flags t);
  update_irq t

(* Before R#4 takes its new value: a timer that starts counts from [at]; one
   that keeps running keeps its grid. *)
let start_if_stopped t timer on ~at =
  if on && not (running t timer) then timer.next <- at + (count t timer * timer.period)

let adpcm_buffer_ready t =
  if Y8950_adpcm.buffer_ready_on_flag_write t.adpcm then set_status t status_buf_rdy

(* openMSX Y8950::reset: R#4 masks the end of sample and buffer ready
   flags, timers stopped; R#19 0x0F, "fixes 'Thunderbirds are Go'". *)
let reset_flags = 0x18
let reset_io_data = 0x0F

let reset_registers t =
  Bytes.fill t.regs 0 registers '\000';
  Bytes.set_uint8 t.regs reg_flags reset_flags;
  Bytes.set_uint8 t.regs reg_io_data reset_io_data

let create ?(periphery = Music_module) () =
  let t =
    { regs = Bytes.create registers; latch = 0; status = 0; mask = 0;
      t1 = new_timer ~flag:status_t1 ~period:timer1_period ~value_reg:reg_timer1 ~start_bit:start_t1;
      t2 = new_timer ~flag:status_t2 ~period:timer2_period ~value_reg:reg_timer2 ~start_bit:start_t2;
      periphery;
      adpcm = Y8950_adpcm.create ();
      irq_from = max_int }
  in
  reset_registers t;
  (* the idle ADPCM unit's reset (openMSX Y8950Adpcm::reset) *)
  set_status t status_buf_rdy;
  update_irq t;
  t

let write_address t v = t.latch <- v land 0xFF

(* Register 16h keeps bits 6-7, 17h bits 0-2 (openMSX Y8950::writeReg). *)
let dac_low_bits = 0xC0
let dac_exponent_bits = 0x07

let write_data t ~at v =
  let v = v land 0xFF in
  sync t ~at;
  let r = t.latch in
  if r = reg_flags then begin
    if v land irq_reset_bit <> 0 then reset_status t flags
    else begin
      change_mask t (lnot v land flags);
      start_if_stopped t t.t1 (v land start_t1 <> 0) ~at;
      start_if_stopped t t.t2 (v land start_t2 <> 0) ~at;
      Bytes.set_uint8 t.regs r v
    end;
    adpcm_buffer_ready t
  end
  else if r = reg_dac_low then Bytes.set_uint8 t.regs r (v land dac_low_bits)
  else if r = reg_dac_exponent then Bytes.set_uint8 t.regs r (v land dac_exponent_bits)
  else begin
    Bytes.set_uint8 t.regs r v;
    if r >= reg_adpcm_first && r <= reg_adpcm_last then Y8950_adpcm.write t.adpcm ~at (adpcm_flags t) r v
  end;
  update_irq t

let read_status t ~at =
  sync t ~at;
  t.status land (status_unmasked lor t.mask) lor status_id

let read_data t ~at =
  sync t ~at;
  let r = t.latch in
  if r = reg_keyboard_in then no_keyboard
  else if r = reg_adpcm_data then begin
    let v = Y8950_adpcm.read_data t.adpcm ~at (adpcm_flags t) in
    update_irq t;
    v
  end
  else if r = reg_adpcm_out_low || r = reg_adpcm_out_high then Y8950_adpcm.read_output t.adpcm ~at (adpcm_flags t) r
  else if r = reg_pcm_data then no_ad_converter
  else if r = reg_io_data then
    let control = reg t reg_io_control in
    (reg t reg_io_data land control) lor (io_input t.periphery land lnot control) lor io_high
  else reg t r

let write_timer w timer = State_codec.put_int w timer.next
let read_timer r timer = timer.next <- State_codec.get_int r ~min:0 ~max:max_int

let adpcm_at t ~at =
  let c = Y8950_adpcm.copy t.adpcm in
  Y8950_adpcm.sync c ~at Y8950_adpcm.no_flags;
  c

let write_state w t =
  State_codec.put_bytes w t.regs;
  State_codec.put_int w t.latch;
  State_codec.put_int w t.status;
  State_codec.put_int w t.mask;
  write_timer w t.t1;
  write_timer w t.t2

let periphery t = t.periphery

let read_state r ~periphery =
  let t = create ~periphery () in
  let regs = State_codec.get_bytes r in
  if Bytes.length regs <> registers then State_codec.fail "invalid Y8950 register file";
  Bytes.blit regs 0 t.regs 0 registers;
  t.latch <- State_codec.get_int r ~min:0 ~max:0xFF;
  t.status <- State_codec.get_int r ~min:0 ~max:0xFF;
  t.mask <- State_codec.get_int r ~min:0 ~max:flags;
  if t.mask land lnot flags <> 0 then State_codec.fail "invalid Y8950 status mask";
  if (t.status land status_irq <> 0) <> (t.status land t.mask <> 0) then
    State_codec.fail "Y8950 IRQ bit disagrees with its flags";
  if t.status land status_id <> 0 then State_codec.fail "invalid Y8950 status";
  read_timer r t.t1;
  read_timer r t.t2;
  update_irq t;
  t

let write_adpcm_state w t = Y8950_adpcm.write_state w t.adpcm

let read_adpcm_state r t ~at =
  t.adpcm <- Y8950_adpcm.read_state r ~at;
  update_irq t
