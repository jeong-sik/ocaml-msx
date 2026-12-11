(* Konami SCC: five channels, each playing a 32-byte signed waveform. The
   model follows openMSX 21.0 src/sound/SCC.cc. The chip in Konami's SCC
   MegaROMs runs in Real mode; the SCC-I of the SCC+ sound cartridge runs in
   Compatible or Plus mode, which move the registers (see [write]). The
   notes below are Real mode.

   - Registers, [addr land 0xFF] of the CPU window 0x9800-0x9FFF: 0x00-0x7F
     the waveforms of channels 1-4 (channel 5 plays channel 4's); 0x80-0x9F
     the periods (12 bits, low byte first), volumes (4 bits) and enable mask,
     a 16-byte block shown twice; 0xE0-0xFF the deformation register. Reads
     give the waveform below 0x80 and 0xFF above; a read at 0xE0 or above
     writes 0xFF to the deformation register.
   - Timing: one sample every 32 T-states, sample [k] at T-state [32 k]
     from T-state 0. A channel counts 32 a sample and moves to its next
     waveform byte every period + 1 counts: 3579545 / (32 (period + 1)) Hz.
     A period of 8 or less stops it. A write shows from its T-state on; a
     period write restarts the count at the first sample after it.
   - Level: a byte plays as (sample * volume) asr 4.
   - A stopped channel (period 8 or less) holds the level it latched at
     its last period write, as openMSX's out[] does: later waveform and
     volume writes do not reach it, which is how SCC sample players hold a
     level while they rewrite the waveform. Disabling it drops the level
     to 0 until the next period write.
   - Deformation: bit 0 keeps period bits 8-11 only, bit 1 bits 0-7 only,
     taken when a period is written; bit 5 restarts the waveform on a period
     write; bits 6-7 make waveforms read-only and rotate what the CPU reads
     back, one byte every period + 1 T-states since the deformation timer
     last restarted.

   This module holds what the CPU can reach and what fixes the channels'
   positions: a channel's count is 0 at the sample of its last period write
   ([anchor]) and runs from there, so its position at any sample is a
   function of the registers. Synthesis is the sound observer's
   (Msx_audio); it reads this state and never writes it. *)

let channels = 5
let wave_len = 32
let sample_cycles = 32

(* Below this period the counter does not run (SCC::setFreqVol). *)
let min_running_period = 9
let count_step = 32

type mode = Real | Compatible | Plus

type t = {
  mutable mode : mode;
  wave : int array array;  (** signed, -128..127 *)
  org_period : int array;  (** the period as written *)
  period : int array;  (** as the deformation bits 0-1 cut it at its write *)
  volume : int array;
  mutable enable : int;
  mutable deform : int;
  rotate : bool array;
  read_only : bool array;
  mutable deform_at : int;  (** T-state the deformation timer last restarted *)
  anchor : int array;  (** the sample at which the channel's count was last 0 *)
  anchor_pos : int array;  (** the channel's waveform byte at [anchor] *)
  latched : int array;  (** the level a stopped channel holds *)
}

let signed_byte v = if v land 0x80 <> 0 then (v land 0xff) - 0x100 else v land 0xff
let adjust sample volume = (sample * volume) asr 4
(* The first sample after T-state [at]. *)
let sample_after at = (at / sample_cycles) + 1

let increment t ch = if t.period.(ch) < min_running_period then 0 else count_step

(* Before its anchor a channel holds the byte it restarted at: openMSX
   latches that byte at the period write, and the first sample after the
   write plays it. *)
let position t ch k =
  let n = max 0 (k - t.anchor.(ch)) in
  (t.anchor_pos.(ch) + (n * increment t ch / (t.period.(ch) + 1))) land (wave_len - 1)

let level t ch p = adjust t.wave.(ch).(p) t.volume.(ch)
let enabled t ch = t.enable land (1 lsl ch) <> 0
let mode t = t.mode

let output t k =
  let sum = ref 0 in
  for ch = 0 to channels - 1 do
    if enabled t ch then
      sum := !sum + (if increment t ch = 0 then t.latched.(ch) else level t ch (position t ch k))
  done;
  !sum

let effective_period t per =
  if t.deform land 0x02 <> 0 then per land 0xff
  else if t.deform land 0x01 <> 0 then per lsr 8
  else per

(* SCC::setFreqVol for a period: the count restarts at the first sample
   after the write, the position too with deformation bit 5. *)
let set_period t ~at ch per =
  let k = sample_after at in
  let pos = position t ch k in
  t.org_period.(ch) <- per;
  t.period.(ch) <- effective_period t per;
  t.anchor.(ch) <- k;
  if t.deform land 0x20 <> 0 then begin
    t.anchor_pos.(ch) <- 0;
    t.deform_at <- at
  end
  else t.anchor_pos.(ch) <- pos;
  (* openMSX latches the byte it restarts at; a disabled channel's latch is
     cleared by the next sample it spends disabled, which this model takes
     as at once. *)
  t.latched.(ch) <- (if enabled t ch then level t ch t.anchor_pos.(ch) else 0)

(* The 16-byte block at 0x80 (and 0x90). *)
let set_freq_vol t ~at a v =
  let a = a land 0x0f in
  if a < 0x0a then begin
    let ch = a / 2 and org = t.org_period.(a / 2) in
    let per = if a land 1 = 1 then ((v land 0x0f) lsl 8) lor (org land 0xff) else (org land 0xf00) lor v in
    set_period t ~at ch per
  end
  else if a < 0x0f then t.volume.(a - 0x0a) <- v land 0x0f
  else begin
    for ch = 0 to channels - 1 do
      if v land (1 lsl ch) = 0 then t.latched.(ch) <- 0
    done;
    t.enable <- v
  end

(* A top-level function, not a closure over [t]: deformation writes come
   with sound off too, and must not allocate. *)
let set_channels t lo hi ~rotate ~read_only =
  for ch = lo to hi do
    t.rotate.(ch) <- rotate;
    t.read_only.(ch) <- read_only
  done

(* SCC::setDeformRegHelper: the SCC-I ignores bit 7. *)
let set_deform_mode t v =
  t.deform <- v;
  let v = match t.mode with Real -> v | Compatible | Plus -> v land 0x7f in
  match v land 0xc0 with
  | 0x00 -> set_channels t 0 4 ~rotate:false ~read_only:false
  | 0x40 -> set_channels t 0 4 ~rotate:true ~read_only:true
  | 0x80 ->
    set_channels t 0 2 ~rotate:false ~read_only:false;
    set_channels t 3 4 ~rotate:true ~read_only:true
  | _ ->
    set_channels t 0 2 ~rotate:true ~read_only:true;
    set_channels t 3 4 ~rotate:false ~read_only:true

let set_deform t ~at v =
  if v <> t.deform then begin
    t.deform_at <- at;
    set_deform_mode t v
  end

let write_wave t ch a v =
  if not t.read_only.(ch) then begin
    let p = a land (wave_len - 1) and s = signed_byte v in
    t.wave.(ch).(p) <- s;
    (* Outside Plus mode channel 5 plays channel 4's waveform. *)
    if ch = 3 && t.mode <> Plus then t.wave.(4).(p) <- s
  end

let write t ~at a v =
  let a = a land 0xff and v = v land 0xff in
  match t.mode with
  | Real ->
    if a < 0x80 then write_wave t (a lsr 5) a v
    else if a < 0xa0 then set_freq_vol t ~at a v
    else if a >= 0xe0 then set_deform t ~at v
  | Compatible ->
    if a < 0x80 then write_wave t (a lsr 5) a v
    else if a < 0xa0 then set_freq_vol t ~at a v
    else if a >= 0xc0 && a < 0xe0 then set_deform t ~at v
  | Plus ->
    if a < 0xa0 then write_wave t (a lsr 5) a v
    else if a < 0xc0 then set_freq_vol t ~at a v
    else if a < 0xe0 then set_deform t ~at v

let read_wave t ~at ch a =
  let shift =
    if not t.rotate.(ch) then 0
    else
      let period_ch = if ch = 3 && t.mode <> Plus && t.deform land 0xc0 = 0x40 then 4 else ch in
      (at - t.deform_at) / (t.period.(period_ch) + 1)
  in
  t.wave.(ch).((a + shift) land (wave_len - 1)) land 0xff

let read t ~at a =
  let a = a land 0xff in
  let deform_at = match t.mode with Real -> a >= 0xe0 | Compatible | Plus -> a >= 0xc0 && a < 0xe0 in
  if deform_at then set_deform t ~at 0xff;
  match t.mode with
  | Real -> if a < 0x80 then read_wave t ~at (a lsr 5) a else 0xff
  | Compatible ->
    if a < 0x80 then read_wave t ~at (a lsr 5) a
    else if a >= 0xa0 && a < 0xc0 then read_wave t ~at 4 a
    else 0xff
  | Plus -> if a < 0xa0 then read_wave t ~at (a lsr 5) a else 0xff

(* The rotation flags hang on the mode (bit 7 above), so they are rebuilt. *)
let set_mode t mode =
  t.mode <- mode;
  set_deform_mode t t.deform

(* SCC::powerUp: an SCC-I back in Compatible mode, waveforms 0xFF, volumes
   15, periods 0, every channel off and at byte 0. A period of 0 does not
   count and deformation 0 does not rotate, so the anchors and the
   deformation timer start at T-state 0 whenever the power comes up: the
   first period or deformation write that makes them matter sets them. *)
let power_up t =
  (match t.mode with Real -> () | Compatible | Plus -> t.mode <- Compatible);
  set_deform_mode t 0;
  t.enable <- 0;
  Array.iter (fun w -> Array.fill w 0 wave_len (-1)) t.wave;
  Array.fill t.volume 0 channels 15;
  Array.fill t.org_period 0 channels 0;
  Array.fill t.period 0 channels 0;
  Array.fill t.anchor 0 channels 0;
  Array.fill t.anchor_pos 0 channels 0;
  Array.fill t.latched 0 channels 0;
  t.deform_at <- 0

let create ~mode =
  let t =
    { mode;
      wave = Array.init channels (fun _ -> Array.make wave_len 0);
      org_period = Array.make channels 0;
      period = Array.make channels 0;
      volume = Array.make channels 0;
      enable = 0;
      deform = 0;
      rotate = Array.make channels false;
      read_only = Array.make channels false;
      deform_at = 0;
      anchor = Array.make channels 0;
      anchor_pos = Array.make channels 0;
      latched = Array.make channels 0 }
  in
  power_up t;
  t

let write_state w t =
  Array.iter (Array.iter (State_codec.put_int w)) t.wave;
  State_codec.put_int_array w t.org_period;
  State_codec.put_int_array w t.period;
  State_codec.put_int_array w t.volume;
  State_codec.put_int w t.enable;
  State_codec.put_int w t.deform;
  State_codec.put_int w t.deform_at;
  State_codec.put_int_array w t.anchor;
  State_codec.put_int_array w t.anchor_pos;
  State_codec.put_int_array w t.latched

(* The period in use is saved as well as the written one: a later change of
   deformation bits 0-1 does not recompute it (SCC::setDeformReg). The mode
   comes from the cartridge, which the caller sets first. *)
let read_state r t =
  Array.iter (fun w -> Array.iteri (fun p _ -> w.(p) <- State_codec.get_int r ~min:(-128) ~max:127) w) t.wave;
  State_codec.fill_int_array r ~min:0 ~max:0xfff t.org_period;
  State_codec.fill_int_array r ~min:0 ~max:0xfff t.period;
  State_codec.fill_int_array r ~min:0 ~max:15 t.volume;
  t.enable <- State_codec.get_int r ~min:0 ~max:0xff;
  set_deform_mode t (State_codec.get_int r ~min:0 ~max:0xff);
  t.deform_at <- State_codec.get_int r ~min:0 ~max:max_int;
  State_codec.fill_int_array r ~min:0 ~max:max_int t.anchor;
  State_codec.fill_int_array r ~min:0 ~max:(wave_len - 1) t.anchor_pos;
  State_codec.fill_int_array r ~min:(adjust (-128) 15) ~max:(adjust 127 15) t.latched;
  for ch = 0 to channels - 1 do
    if t.latched.(ch) <> 0 && not (enabled t ch) then State_codec.fail "invalid SCC level for a disabled channel"
  done
