(* The Moonsound's YMF278B as the machine sees it: its FM part's
   registers, status and timers, and the port side of its wave part. See
   moonsound.mli; the behaviour follows openMSX 21.0
   src/sound/YMF278B.cc, YMF262.cc and EmuTimer.cc (GPL, read for
   behaviour only). *)

let registers = Opl3.registers
let bank = 0x100
let byte_mask = 0xFF

(* Register 04h: IRQ reset, the two flag masks and the two timer starts *)
let reg_timer1 = 0x02
let reg_timer2 = 0x03
let reg_flags = 0x04
let irq_reset_bit = 0x80
let start_t1 = 0x01
let start_t2 = 0x02

(* 105h: bit 0 NEW (OPL3 mode), bit 1 NEW2 (the wave part's ports) *)
let reg_new = 0x105
let new_bit = 0x01
let new2_bit = 0x02

(* Status bits (openMSX YMF262.hh, YMF278B::readYMF278Status) *)
let status_irq = 0x80
let status_t1 = 0x40
let status_t2 = 0x20
let flags = status_t1 lor status_t2
let status_busy = 0x01
let status_new2 = 0x02
let status_load = 0x02

(* Time. The YMF278B runs on 33.8688 MHz, the Z80 on 3579545 Hz: one
   master clock is 3579545/33868800 T-states. A timer counts 72 x 38
   master clocks (openMSX EmuTimer::createOPL4_1; timer 2 four times
   that), 19 x 715909 / 47040 T-states (about 289.16): its overflows are
   kept to 1/47040 of a T-state, so none drifts. *)
let z80_hz = 3579545
let master_hz = 33868800
let units_per_t = 47040
let timer1_units = 13602271
let timer2_units = 4 * timer1_units
let timer_range = 256

(* A delay of [clocks] master clocks in whole T-states: a read at T-state
   [at] sees it while [at < from + delay]. *)
let delay clocks = ((clocks * z80_hz) + master_hz - 1) / master_hz

(* Register select and register write keep the chip busy for 56 master
   clocks (openMSX FM_REG_SELECT_DELAY, FM_REG_WRITE_DELAY). *)
let fm_busy = delay 56

(* The wave part (YMF278B.cc): a register select or write keeps it busy
   88 clocks, a write to R#3-R#6 28 and a read of them 38; loading a wave
   (a write to 08h-1Fh) shows the load bit for 10000 clocks, openMSX's
   measure of the datasheet's 300 us. *)
let wave_busy = delay 88
let memory_write_busy = delay 28
let memory_read_busy = delay 38
let load_time = delay 10000
let max_busy = max fm_busy wave_busy
let memory_register r = r >= 3 && r <= 6
let wave_load_register r = r >= 0x08 && r <= 0x1F

type timer = {
  flag : int;
  units : int;  (* 1/47040 T-states a count *)
  value_reg : int;
  mutable running : bool;
  mutable next : int;  (* T-state of the next overflow ... *)
  mutable rem : int;  (* ... and 1/47040 T-states past it, 0 <= rem < 47040 *)
}

type t = {
  regs : Bytes.t;
  mutable latch : int;  (* 000h-1FFh: 0xC6 selects the second bank *)
  mutable status : int;
  mutable mask : int;  (* flags that raise the IRQ: ~R#4 & 0x60 *)
  mutable new2_pending : bool;  (* the next status read shows bit 1, once *)
  mutable new2_signalled : bool;  (* NEW2 was set since power-on *)
  mutable busy_until : int;
  t1 : timer;
  t2 : timer;
  mutable irq_from : int;
  wave : Ymf278.t;
  mutable wave_latch : int;
  mutable load_until : int;
}

let reg t r = Bytes.get_uint8 t.regs r
let register t r = reg t (r land (registers - 1))
let register_file t = t.regs
let latch t = t.latch
let irq_from t = t.irq_from

let new_timer ~flag ~units ~value_reg = { flag; units; value_reg; running = false; next = 0; rem = 0 }

let count t timer = timer_range - reg t timer.value_reg

(* The overflow's T-state, rounded up: the first T-state that sees it. *)
let overflow_t timer = if timer.rem > 0 then timer.next + 1 else timer.next

let update_irq t =
  t.irq_from <-
    (if t.status land status_irq <> 0 then 0
     else
       let due timer = if timer.running && timer.flag land t.mask <> 0 then overflow_t timer else max_int in
       min (due t.t1) (due t.t2))

(* openMSX YMF262::setStatus / resetStatus / changeStatusMask. A flag is
   set even when masked; the mask decides the IRQ bit. *)
let set_status t f =
  t.status <- t.status lor f;
  if t.status land t.mask <> 0 then t.status <- t.status lor status_irq

let reset_status t f =
  t.status <- t.status land lnot f;
  if t.status land t.mask = 0 then t.status <- t.status land lnot status_irq

let change_mask t m =
  t.mask <- m;
  t.status <- t.status land m;
  if t.status <> 0 then t.status <- t.status lor status_irq

(* Move an overflow on by [u] units. *)
let add_units timer u =
  let r = timer.rem + u in
  timer.next <- timer.next + (r / units_per_t);
  timer.rem <- r mod units_per_t

(* Spans this long in T-states are walked in steps, so that a span in
   units stays well inside an int. *)
let max_span = 1 lsl 40

(* Overflows up to and including T-state [at] (EmuTimer::executeUntil:
   each schedules the next from itself, at the count as it stands). *)
let rec sync_timer t timer ~at =
  if timer.running && overflow_t timer <= at then begin
    let p = count t timer * timer.units in
    let span = at - timer.next in
    if span > max_span then begin
      add_units timer (max_span * units_per_t / p * p);
      sync_timer t timer ~at
    end
    else begin
      let past = (span * units_per_t) - timer.rem in
      add_units timer (((past / p) + 1) * p);
      set_status t timer.flag
    end
  end

let sync t ~at =
  sync_timer t t.t1 ~at;
  sync_timer t t.t2 ~at;
  update_irq t

(* EmuTimer::setStart: a timer that starts counts from [at]; one that
   keeps running keeps its grid. *)
let set_start t timer on ~at =
  if on && not timer.running then begin
    timer.next <- at;
    timer.rem <- 0;
    add_units timer (count t timer * timer.units)
  end;
  timer.running <- on

(* openMSX YMF262::reset at power-on: registers 0, timers stopped, both
   flags unmasked (R#4 written 0). *)
let create_with wave =
  let t =
    { regs = Bytes.make registers '\000'; latch = 0; status = 0; mask = flags; new2_pending = false;
      new2_signalled = false; busy_until = 0;
      t1 = new_timer ~flag:status_t1 ~units:timer1_units ~value_reg:reg_timer1;
      t2 = new_timer ~flag:status_t2 ~units:timer2_units ~value_reg:reg_timer2;
      irq_from = max_int; wave; wave_latch = 0; load_until = 0 }
  in
  update_irq t;
  t

let create ?rom () = create_with (Ymf278.create ?rom ())

let opl3_mode t = reg t reg_new land new_bit <> 0

(* YMF262::writeReg: outside OPL3 mode the second bank answers at 105h
   only; its other registers are the first bank's. *)
let data_register t = if opl3_mode t || t.latch = reg_new then t.latch else t.latch land byte_mask

let write_address t ~at ~second v =
  t.latch <- (v land byte_mask) lor (if second then bank else 0);
  t.busy_until <- at + fm_busy

let write_data t ~at v =
  let v = v land byte_mask in
  sync t ~at;
  t.busy_until <- at + fm_busy;
  let r = data_register t in
  Bytes.set_uint8 t.regs r v;
  if r = reg_flags then begin
    if v land irq_reset_bit <> 0 then reset_status t flags
    else begin
      change_mask t (lnot v land flags);
      set_start t t.t1 (v land start_t1 <> 0) ~at;
      set_start t t.t2 (v land start_t2 <> 0) ~at
    end
  end
  else if r = reg_new && v land new2_bit <> 0 && not t.new2_signalled then begin
    (* "Verified on real YMF278: When NEW2 bit is first set, a read from
       the status register (once) returns bit 1 set" (YMF262.cc) *)
    t.new2_pending <- true;
    t.new2_signalled <- true
  end;
  update_irq t

let read_status t ~at =
  sync t ~at;
  let v =
    t.status
    lor (if t.new2_pending then status_new2 else 0)
    lor (if at < t.load_until then status_load else 0)
    lor if at < t.busy_until then status_busy else 0
  in
  t.new2_pending <- false;
  v

let read_data t = reg t t.latch

(* The wave part's ports, 0x7E and 0x7F. "Writes are ignored when NEW2=0
   (both register select and register write)"; reads are not. *)
let new2 t = reg t reg_new land new2_bit <> 0
let wave t = t.wave
let wave_latch t = t.wave_latch

let wave_select t ~at v =
  if new2 t then begin
    t.wave_latch <- v land byte_mask;
    t.busy_until <- at + wave_busy
  end

let wave_write t ~at v =
  if new2 t then begin
    if wave_load_register t.wave_latch then t.load_until <- at + load_time;
    t.busy_until <- at + (if memory_register t.wave_latch then memory_write_busy else wave_busy);
    Ymf278.write t.wave t.wave_latch v
  end

let wave_read t ~at =
  if memory_register t.wave_latch then t.busy_until <- at + memory_read_busy;
  Ymf278.read t.wave t.wave_latch

(* --- save state *)

let max_period = (timer_range * timer2_units / units_per_t) + 1

let write_timer w timer =
  State_codec.put_bool w timer.running;
  State_codec.put_int w timer.next;
  State_codec.put_int w timer.rem

let read_timer r timer ~at =
  timer.running <- State_codec.get_bool r;
  timer.next <- State_codec.get_int r ~min:0 ~max:(at + max_period);
  timer.rem <- State_codec.get_int r ~min:0 ~max:(units_per_t - 1)

let write_state w t =
  State_codec.put_bytes w t.regs;
  State_codec.put_int w t.latch;
  State_codec.put_int w t.status;
  State_codec.put_int w t.mask;
  State_codec.put_bool w t.new2_pending;
  State_codec.put_bool w t.new2_signalled;
  State_codec.put_int w t.busy_until;
  write_timer w t.t1;
  write_timer w t.t2;
  State_codec.put_int w t.wave_latch;
  State_codec.put_int w t.load_until;
  Ymf278.write_state w t.wave

let read_state r ~at ~wave =
  let t = create () in
  let regs = State_codec.get_bytes r in
  if Bytes.length regs <> registers then State_codec.fail "invalid Moonsound register file";
  Bytes.blit regs 0 t.regs 0 registers;
  t.latch <- State_codec.get_int r ~min:0 ~max:(registers - 1);
  t.status <- State_codec.get_int r ~min:0 ~max:byte_mask;
  t.mask <- State_codec.get_int r ~min:0 ~max:flags;
  if t.mask land lnot flags <> 0 then State_codec.fail "invalid Moonsound status mask";
  if t.status land lnot (status_irq lor flags) <> 0 then State_codec.fail "invalid Moonsound status";
  if (t.status land status_irq <> 0) <> (t.status land t.mask <> 0) then
    State_codec.fail "Moonsound IRQ bit disagrees with its flags";
  t.new2_pending <- State_codec.get_bool r;
  t.new2_signalled <- State_codec.get_bool r;
  if t.new2_pending && not t.new2_signalled then State_codec.fail "invalid Moonsound NEW2 signal";
  t.busy_until <- State_codec.get_int r ~min:0 ~max:(at + if wave then max_busy else fm_busy);
  read_timer r t.t1 ~at;
  read_timer r t.t2 ~at;
  update_irq t;
  if not wave then t
  else begin
    let wave_latch = State_codec.get_int r ~min:0 ~max:byte_mask in
    let load_until = State_codec.get_int r ~min:0 ~max:(at + load_time) in
    { t with wave = Ymf278.read_state r; wave_latch; load_until }
  end
