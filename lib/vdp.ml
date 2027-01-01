(* V9938 의 TMS9918 호환 표면. 모드 비트: M3 = R0 bit1, M2 = R1 bit3,
   M1 = R1 bit4 (텍스트). 테이블 베이스:
   TEXT   NT=R2<<10, PT=R4<<8,  색 = R7 (FG<<4|BG)
   G1     NT=R2<<10, PT=R4<<11, CT=R3<<6 (타일/8 바이트)
   G2     NT=R2<<10, PT=R4<<11, CT=R3<<6 — 어드레싱에 0x800/0x40 미러
   팔레트 쓰기: 0x9A 인덱스, 0x9B 두 번 — 첫 (R<<4|B), 둘째 (G<<4).
   VBlank: 마지막 표시 줄 다음 줄의 왼쪽 테두리에서 status0 bit7 과 INT.
   IE = R1 bit5. *)

(* The next VRAM access of a command that the engine runs by itself. A write
   holds the byte read for it: HMMM and YMMM copy it, a dot command changes one
   dot of it. LMMM reads its source dot first. *)
type access =
  | Point_read
  | Pset_read
  | Pset_write of int
  | Srch_read
  | Line_read
  | Line_write of int
  | Hmmv_write
  | Hmmm_read
  | Hmmm_write of int
  | Ymmm_read
  | Ymmm_write of int
  | Lmmv_read
  | Lmmv_write of int
  | Lmmm_source
  | Lmmm_read of int
  | Lmmm_write of { source : int; under : int }

type engine = {
  mutable next : access;
  mutable at : int;  (* when: the VDP tick from the sync of [line] *)
  mutable x : int;  (* ADX, the X of the destination *)
  mutable units : int;  (* ANX: the units left in the row; LINE counts its dots up *)
  mutable cpu_slots : int list;  (* the slots the CPU has taken, as [at], in order *)
}

(* What changes from frame to frame without a register write. *)
type phase = {
  blink_on : bool;
      (* the ON period of R#13: TEXT2 shows the marked characters in the R#12
         colours, and a bitmap mode shows the even page *)
  odd_field : bool;  (* S#2 EO *)
  down : int;  (* the lines from the usual place of the picture down to it *)
}

type t = {
  regs : int array;
  mutable waiting : (int * int) list;
      (* a register and its bits of [bits_at_line_start] as last written, until
         they reach [regs] *)
  vram : Bytes.t;
  written_over : Vram_history.t;
  mutable addr : int;
  mutable write_mode : bool;
  mutable latch_first : bool;  (* the next 0x99 byte is a first one *)
  mutable pal_first : bool;  (* the next 0x9A byte is a first one *)
  mutable data_latch : int;  (* the first byte of either, and the last 0x9B byte *)
  mutable read_buf : int;
  mutable pal_idx : int;
  palette : int array;
  mutable status0 : int;
  mutable status1 : int;
  mutable collision_x : int;  (* S#3 and S#4 *)
  mutable collision_y : int;  (* S#5 and S#6 *)
  (* What a read of S#0 has found of this line's sprites before the line's end,
     where the rest comes *)
  mutable fifth_told : bool;
  mutable collision_told : bool;
  (* The display line counter: 0 in display line 0. It goes on below the picture
     and in the border above the next one until its reset there, which takes it
     back as many lines as the picture is away. *)
  mutable line : int;
  mutable cycle_in_line : int;  (* from the horizontal sync *)
  mutable frame_line : int;  (* from the start of the frame *)
  mutable counter_reset : int option;  (* the [frame_line] of the next reset in this frame *)
  mutable in_display : bool;  (* the slots are those of the display *)
  mutable pal : bool;
  mutable phase : phase;
  mutable blink_count : int;  (* the frames left of this R#13 period; 0: it does not end *)
  (* 화면 줄마다 그 줄의 표시가 시작될 때의 레지스터와 팔레트. 화면은 프레임
     끝의 값이 아니라 줄마다 이 값으로 그린다 (openMSX 는 레지스터 쓰기 시각
     까지의 픽셀을 옛 값으로 그린다). 줄 y 의 값은 line_regs.(y * reg_count ..)
     와 line_pal.(y * 16 ..), line_phase.(y) 에 있고, 한 번도 잡히지 않은 줄은
     line_seen.(y) = false 라 지금 값을 쓴다. 저장 상태에 넣지 않는다: 복원하면
     지금 값으로 채운다. 화면 줄 y 에는 표시 줄 y - line_phase.(y).down 이 있고,
     그런 표시 줄이 없으면 테두리다. VRAM 은 line_writes.(y) 번째 쓰기 앞의
     것이다. *)
  line_regs : int array;
  line_pal : int array;
  line_phase : phase array;
  line_writes : int array;
  line_seen : bool array;
  (* The command that runs, one VRAM access at a time in the slots the display
     leaves free. CE is set while there is one, or a transfer. *)
  mutable engine : engine option;
  (* LMMC/HMMC 전송 상태 — CMR 를 쓰면 진입, R#44(CLR) 쓰기마다
     1바이트가 흘러간다 (openMSX setCmdReg case 0x0C). *)
  mutable tx_active : bool;
  mutable tx_hm : bool;
  mutable tx_dx : int;
  mutable tx_adx : int;
  mutable tx_anx : int;
  mutable tx_nx : int;
  mutable tx_dy : int;
  mutable tx_ny : int;
  mutable cmd_tr : bool;
  (* SRCH 가 경계를 찾으면 서고 S#9 를 읽으면 내려가는 S#2 bit4(BD), 그리고
     S#8/S#9 가 돌려주는 ASX. 명령 엔진이 원본의 X 를 세는 10비트 레지스터라
     SRCH 만이 아니라 LINE·LMMM·HMMM·LMCM 도 움직인다(openMSX getBorderX). *)
  mutable cmd_bd : bool;
  mutable cmd_asx : int;
  (* CMR 발행 전 R#44 쓰기 — 명령 시작 시 첫 픽셀로 소비된다
     (openMSX transfer 플래그는 명령 밖에서도 세운다). *)
  mutable tx_pending : bool;
  (* 포트 쓰기 로그 — 부트 디버깅용 링버퍼. *)
  mutable wlog : (int * int * int) array;
  mutable wlog_i : int;
  (* 최근 명령 발행 이력 — 부트 디버깅용. *)
  mutable cmd_log : (int * int * int * int) list;
}

let ntsc_lines = 262
let pal_lines = 313
let frame_lines t = if t.pal then pal_lines else ntsc_lines
let cycles_per_line = 228
let visible_lines t = if t.regs.(9) land 0x80 = 0 then 192 else 212

(* R#18 moves the picture right (bits 3-0, dots) and down (bits 7-4, lines) by
   (digit xor 7) - 7: from -7 to 8, and 0 leaves it in the middle (openMSX
   execHorAdjust, getVerticalAdjust). *)
let adjust digit = (digit lxor 7) - 7
let adjust_right t = adjust (t.regs.(18) land 0x0f)
let adjust_down t = adjust (t.regs.(18) lsr 4)

(* A frame starts in the border above the picture. Its line counter resets 15
   lines later, or as many more or fewer as R#18 then moves the picture down;
   display line 0 follows 17 (NTSC) or 44 (PAL) lines after that, 10 more with
   192 lines (openMSX scheduleLineCountReset, execLineCountReset). *)
let usual_reset = 15

let reset_to_display t ~pal =
  (if pal then 44 else 17) + if visible_lines t = 212 then 0 else 10

(* The frame line of display line 0 with R#18 = 0 *)
let usual_place t = usual_reset + reset_to_display t ~pal:t.pal

(* V9938 초기 팔레트 (data book appendix 8) — GGRRBB 3비트 채널. *)
let default_palette =
  [| 0x000; 0x000; 0x611; 0x733; 0x117; 0x327; 0x151; 0x627;
     0x171; 0x373; 0x661; 0x664; 0x411; 0x265; 0x555; 0x777 |]

let grb_to_rgb v =
  let g = (v lsr 8) land 7 and r = (v lsr 4) land 7 and b = v land 7 in
  ((r * 255) / 7, (g * 255) / 7, (b * 255) / 7)

(* The V9938 has R#0-R#46 (R#32-R#46 drive the command engine). openMSX
   VDP::changeRegister drops a write to R#47-R#63, which the indirect port
   0x9B can name through R#17. *)
let reg_count = 47

(* 줄 스냅샷을 두는 표시 줄 수 (R#9 LN 의 212 줄까지 담는다). *)
let max_snap_lines = 256

let first_phase = { blink_on = false; odd_field = true; down = 0 }

(* At the start of a frame (openMSX VDP::reset), with R#0 to R#46 at 0. The line
   counter stands as if frames had gone before. *)
let create () =
  let pal = Array.make 16 0 in
  Array.iteri (fun i v -> pal.(i) <- v) default_palette;
  let t = {
    regs = Array.make reg_count 0;
    waiting = [];
    vram = Bytes.make 0x20000 '\000';
    written_over = Vram_history.create ();
    addr = 0;
    write_mode = false;
    latch_first = true;
    pal_first = true;
    data_latch = 0;
    read_buf = 0;
    pal_idx = 0;
    palette = pal;
    status0 = 0;
    status1 = 0;
    collision_x = 0;
    collision_y = 0;
    fifth_told = false;
    collision_told = false;
    line = 0;
    cycle_in_line = 0;
    frame_line = 0;
    counter_reset = Some usual_reset;
    in_display = false;
    pal = false;
    phase = first_phase;
    blink_count = 0;
    line_regs = Array.make (max_snap_lines * reg_count) 0;
    line_pal = Array.make (max_snap_lines * 16) 0;
    line_phase = Array.make max_snap_lines first_phase;
    line_writes = Array.make max_snap_lines 0;
    line_seen = Array.make max_snap_lines false;
    engine = None;
    tx_active = false;
    tx_hm = false;
    tx_dx = 0;
    tx_adx = 0;
    tx_anx = 0;
    tx_nx = 0;
    tx_dy = 0;
    tx_ny = 0;
    cmd_tr = false;
    cmd_bd = false;
    cmd_asx = 0;
    tx_pending = false;
    wlog = Array.make 65536 (0, 0, 0);
    wlog_i = 0;
    cmd_log = [];
  } in
  t.line <- frame_lines t - usual_place t;
  t

(* V9938 화면 모드표 (application manual 표 "screen mode register bits";
   openMSX DisplayMode 의 base 코드와 같은 비트 배치 M1=bit0 … M5=bit4).
   M1 = R#1 bit4, M2 = R#1 bit3, M3 = R#0 bit1, M4 = R#0 bit2, M5 = R#0 bit3.
   표에 없는 조합은 코드를 그대로 든 Undefined 다 — 렌더러가 무엇을 그리든
   관측자는 기계가 무슨 모드라고 말하는지를 받는다. *)
type display_mode =
  | Text1
  | Text2
  | Multicolor
  | Graphic1
  | Graphic2
  | Graphic3
  | Graphic4
  | Graphic5
  | Graphic6
  | Graphic7
  | Undefined of int

let display_mode_code t =
  let r0 = t.regs.(0) and r1 = t.regs.(1) in
  ((r1 lsr 4) land 1)
  lor (((r1 lsr 3) land 1) lsl 1)
  lor (((r0 lsr 1) land 1) lsl 2)
  lor (((r0 lsr 2) land 1) lsl 3)
  lor (((r0 lsr 3) land 1) lsl 4)

let display_mode t =
  match display_mode_code t with
  | 0x00 -> Graphic1
  | 0x04 -> Graphic2
  | 0x08 -> Graphic3
  | 0x0c -> Graphic4
  | 0x10 -> Graphic5
  | 0x14 -> Graphic6
  | 0x1c -> Graphic7
  | 0x02 -> Multicolor
  | 0x01 -> Text1
  | 0x09 -> Text2
  | code -> Undefined code

let text_timing t =
  match display_mode t with
  | Text1 | Text2 | Undefined 0x05 -> true
  | Multicolor | Graphic1 | Graphic2 | Graphic3 | Graphic4 | Graphic5
  | Graphic6 | Graphic7 | Undefined _ -> false

(* Where things happen in a line, in VDP ticks from its horizontal sync, as in
   openMSX VDP.hh and VDP.cc. A Z80 cycle is 6 ticks. R#18 moves these places by
   up to 32 ticks on a VDP; here they stay where R#18 = 0 has them. *)
let ticks_per_cycle = 6
let line_start_tick = 144  (* syncAtNextLine *)
let slots_tick = 162  (* isSlotTableDisplayEnabled *)
let border_tick = 100 + 102  (* the left border *)
let left_edge t = border_tick + 56 + if text_timing t then 36 else 0
let right_edge t = left_edge t + if text_timing t then 960 else 1024

(* The first cycle that is not before a tick. *)
let cycle_at tick = (tick + ticks_per_cycle - 1) / ticks_per_cycle

let line_start_cycle = cycle_at line_start_tick
let slots_cycle = cycle_at slots_tick
let border_cycle = cycle_at border_tick

let now_tick t = t.cycle_in_line * ticks_per_cycle

(* S#2 HR (bit 5) is 1 from the right edge of the display, for 312 ticks or 404
   in the text modes (openMSX getHR). *)
let horizontal_retrace t =
  let since = now_tick t - right_edge t in
  (since + Vdp_slots.ticks_per_line) mod Vdp_slots.ticks_per_line
  < if text_timing t then 404 else 312

(* S#2 VR (bit 6) is 0 from the left border of the line before the display to
   that of the line after it, where S#0 F rises (openMSX peekStatusReg). *)
let vertical_retrace t =
  let since line = t.line > line || (t.line = line && t.cycle_in_line >= border_cycle) in
  since (visible_lines t) || not (since (-1))

let line_interrupts t = t.regs.(0) land 0x10 <> 0  (* IE1 *)
let matched_line t = (t.regs.(19) - t.regs.(23)) land 0xff

(* S#1 FH (bit 0) without line interrupts: 1 from the right edge of the matched
   line to the left border of the next one, however often it is read (openMSX
   peekStatusReg). The last line before the counter resets still has its next
   line, which the counter leaves in the middle of that time. *)
let after_matched_line t =
  let reset_in_this_line =
    t.counter_reset = None && t.frame_line = usual_reset + adjust_down t
  in
  let line_before = if reset_in_this_line then t.line + frame_lines t - 1 else t.line - 1 in
  (t.line = matched_line t && now_tick t >= right_edge t)
  || (line_before = matched_line t && now_tick t < border_tick)

let display_mode_to_string = function
  | Text1 -> "TEXT1"
  | Text2 -> "TEXT2"
  | Multicolor -> "MULTICOLOR"
  | Graphic1 -> "GRAPHIC1"
  | Graphic2 -> "GRAPHIC2"
  | Graphic3 -> "GRAPHIC3"
  | Graphic4 -> "GRAPHIC4"
  | Graphic5 -> "GRAPHIC5"
  | Graphic6 -> "GRAPHIC6"
  | Graphic7 -> "GRAPHIC7"
  | Undefined code -> Printf.sprintf "UNDEFINED(0x%02x)" code

(* All bitmap users share native pixel geometry. VRAM is stored in physical
   bank order: SCREEN7/8 interleave successive CPU bytes across 64K banks. *)
type bitmap_layout = { width : int; pixels_per_byte : int; planar : bool }

let bitmap_layout t =
  match display_mode t with
  | Graphic5 -> { width = 512; pixels_per_byte = 4; planar = false }
  | Graphic6 -> { width = 512; pixels_per_byte = 2; planar = true }
  | Graphic7 -> { width = 256; pixels_per_byte = 1; planar = true }
  | _ -> { width = 256; pixels_per_byte = 2; planar = false }

let pixels_per_byte t = (bitmap_layout t).pixels_per_byte
let reg16 t lo hi = ((t.regs.(hi) land 1) lsl 8) lor t.regs.(lo)
let reg_y t lo hi = ((t.regs.(hi) land 3) lsl 8) lor t.regs.(lo)

(* R#8 VR (bit 3) tells the VDP how its DRAM is wired. With VR = 1 (64K
   chips) every address reaches the 128K; with VR = 0 (16K chips) the VDP
   drives only 15 address bits, so each access lands in 0x0000-0x7FFF
   (openMSX VDPVRAM::setSizeMask). R#8 is 0 at power-on. *)
let vr_bit = 0x08
let vr0_space = 0x7fff
let vram_space = 0x1ffff
let address_mask t = if t.regs.(8) land vr_bit <> 0 then vram_space else vr0_space

(* The 128K that VR = 1 addresses and the 32K that VR = 0 addresses are the
   same cells wired differently: VR = 0 address x is the cell VR = 1 calls
   [vr0_cell x] (bit 0 set, bits 0-6 moved up one, bits 6-14 moved up two).
   When VR changes, openMSX VDPVRAM::updateVRMode carries the contents over
   with this run of swaps, so what was written under one wiring is found
   under the other where the DRAM holds it. *)
let vr0_cell x = 1 lor ((x land 0x7f) lsl 1) lor ((x land 0x7fc0) lsl 2)

let set_cell t a c =
  let old = Bytes.get t.vram a in
  if old <> c then begin
    Vram_history.record t.written_over a old;
    Bytes.set t.vram a c
  end

let swap_cells t i j =
  let c = Bytes.get t.vram i in
  set_cell t i (Bytes.get t.vram j);
  set_cell t j c

let rewire_vram t ~vr =
  if vr then for x = vr0_space downto 0 do swap_cells t x (vr0_cell x) done
  else for x = 0 to vr0_space do swap_cells t x (vr0_cell x) done

let physical_addr t a =
  let a = a land vram_space in
  let a = if (bitmap_layout t).planar then ((a land 1) lsl 16) lor (a lsr 1) else a in
  a land address_mask t

let vram_addr t extended x y =
  let l = bitmap_layout t in
  let a = physical_addr t
      ((y * (l.width / l.pixels_per_byte))
       + ((x land (l.width - 1)) / l.pixels_per_byte)) in
  if extended then 0x20000 lor (a land 0xffff) else a

(* This machine has 128K VRAM; expansion RAM reads float high and writes
   are discarded, never aliased to a display page. *)
let read_vram t a = if a >= 0x20000 then 0xff else Char.code (Bytes.get t.vram a)
let write_vram t a v =
  if a < 0x20000 then set_cell t a (Char.chr (v land 0xff))

(* What a logical operation makes of the dot [a] and the colour [c]. None:
   it writes nothing, because the operation is transparent and the colour 0 or
   because the code is no operation (openMSX DummyOp). *)
let logical op a c =
  if op land 8 <> 0 && c = 0 then None
  else match op land 7 with
  | 0 -> Some c
  | 1 -> Some (a land c)
  | 2 -> Some (a lor c)
  | 3 -> Some (a lxor c)
  | 4 -> Some (lnot c)
  | _ -> None

let pixel_shift t x =
  let ppb = pixels_per_byte t in
  (ppb - 1 - (x land (ppb - 1))) * (8 / ppb)
let pixel_mask t = (1 lsl (8 / pixels_per_byte t)) - 1
let point t extended x y =
  (read_vram t (vram_addr t extended x y) lsr pixel_shift t x) land pixel_mask t

(* Draws the dot [x] of the byte at [a], which was read as [under]. *)
let draw_dot t a ~under x op color =
  let mask = pixel_mask t and shift = pixel_shift t x in
  match logical op ((under lsr shift) land mask) (color land mask) with
  | None -> ()
  | Some dot ->
    write_vram t a ((under land lnot (mask lsl shift)) lor ((dot land mask) lsl shift))

let pset t extended x y op color =
  let a = vram_addr t extended x y in
  draw_dot t a ~under:(read_vram t a) x op color

let clip_x t ~byte ~reverse ~x ~nx =
  let unit_size = if byte then pixels_per_byte t else 1 in
  let width = (bitmap_layout t).width / unit_size in
  let x = x / unit_size and n = nx / unit_size in
  if x >= width then 1
  else min (if n = 0 then width else n) (if reverse then x + 1 else width - x)
let clip_y ~reverse ~y ~ny =
  let n = if ny = 0 then 1024 else ny in
  if reverse then min n (y + 1) else n

(* The V9938 engine runs only in GRAPHIC 4-7; elsewhere a CMR write ends at
   once (openMSX VDPCmdEngine::executeCommand, scrMode < 0). *)
let commands_enabled t =
  match display_mode t with
  | Graphic4 | Graphic5 | Graphic6 | Graphic7 -> true
  | Text1 | Text2 | Multicolor | Graphic1 | Graphic2 | Graphic3 | Undefined _ -> false

let arg_dix = 0x04
let arg_diy = 0x08
let arg_mxs = 0x10
let arg_mxd = 0x20
let arg_maj = 0x01  (* LINE: the long side is Y *)
let arg_eq = 0x02  (* SRCH: stop at a dot of another colour *)

let arg t bit = t.regs.(45) land bit <> 0
let dir_x t = if arg t arg_dix then -1 else 1
let dir_y t = if arg t arg_diy then -1 else 1
let logical_op t = t.regs.(46) land 0x0f

(* The registers of a command. The engine runs on them as they are: it moves
   DY, NY and SY at the end of a row, a write to one while a command runs
   counts from there, and a command that starts without rewriting them goes on
   from where the last one left them (openMSX VDPCmdEngine). SX and DX are 9
   bits, the others 10. *)
let reg_sx t = reg16 t 32 33
let reg_sy t = reg_y t 34 35
let reg_dx t = reg16 t 36 37
let reg_dy t = reg_y t 38 39
let reg_nx t = reg_y t 40 41
let reg_ny t = reg_y t 42 43

let set_reg_y t lo hi v =
  t.regs.(lo) <- v land 0xff;
  t.regs.(hi) <- (t.regs.(hi) land lnot 3) lor ((v lsr 8) land 3)

let set_sy t v = set_reg_y t 34 35 v
let set_dy t v = set_reg_y t 38 39 v
let set_ny t v = set_reg_y t 42 43 v

(* The X counters go one unit past either end of a row before the engine looks
   at them; 10 bits keep that apart from a dot of a 512-dot row. *)
let x_counter v = v land 0x3ff
let past_row t x = x land (bitmap_layout t).width <> 0
let set_asx t v = t.cmd_asx <- x_counter v

(* A dot the engine reads. Without the expansion RAM the dot is 0xFF, not cut
   to the bits of a dot (openMSX executePoint). *)
let command_point t x y = if arg t arg_mxs then 0xff else point t false x y

(* The block commands: HM in bytes, LM in dots. *)
type block = Hmmv | Hmmm | Ymmm | Lmmv | Lmmm

let unit_width t = function
  | Hmmv | Hmmm | Ymmm -> pixels_per_byte t
  | Lmmv | Lmmm -> 1

(* ASX follows the source of HMMM and LMMM; the others leave it. *)
let walks_source = function Hmmm | Lmmm -> true | Hmmv | Ymmm | Lmmv -> false

(* The units in a row and the rows left, cut at the edges of the screen for
   the destination and, in a copy, the source. YMMM moves the rest of the row
   from DX on. *)
let row_units t block =
  let byte = match block with Hmmv | Hmmm | Ymmm -> true | Lmmv | Lmmm -> false in
  let clip x nx = clip_x t ~byte ~reverse:(arg t arg_dix) ~x ~nx in
  match block with
  | Hmmv | Lmmv -> clip (reg_dx t) (reg_nx t)
  | Hmmm | Lmmm -> min (clip (reg_sx t) (reg_nx t)) (clip (reg_dx t) (reg_nx t))
  | Ymmm -> clip (reg_dx t) 0

let rows_left t block =
  let clip y = clip_y ~reverse:(arg t arg_diy) ~y ~ny:(reg_ny t) in
  match block with
  | Hmmv | Lmmv -> clip (reg_dy t)
  | Hmmm | Lmmm | Ymmm -> min (clip (reg_sy t)) (clip (reg_dy t))

(* The ticks the engine waits from one access to the next (openMSX
   VDPCmdEngine, measured on a V9938): inside a unit, from a unit to the next
   one in the row, and how much longer when the row is done. *)
let read_to_write = 24
let lmmm_source_to_destination = 32
let hmmv_unit = 46
let hmmv_row = 58
let hmmm_unit = 60
let hmmm_row = 68
let ymmm_unit = 36
let ymmm_row = 68
let lmmv_unit = 72
let lmmv_row = 58
let lmmm_unit = 60
let lmmm_row = 68
let line_unit = 84
let line_short_side = 36
let srch_unit = 88

type step = Next of access * int | Done

(* A unit is written. The next one starts with the access [first], [wait]
   ticks on. At the end of a row DY, and SY of a copy, go one row on and NY
   counts it. *)
let next_unit t e block ~first ~wait ~row =
  let dx = dir_x t * unit_width t block in
  e.x <- x_counter (e.x + dx);
  if walks_source block then set_asx t (t.cmd_asx + dx);
  e.units <- e.units - 1;
  if e.units > 0 then Next (first, wait)
  else begin
    let last = rows_left t block = 1 in
    (match block with
     | Hmmv | Lmmv -> ()
     | Hmmm | Ymmm | Lmmm -> set_sy t (reg_sy t + dir_y t));
    set_dy t (reg_dy t + dir_y t);
    set_ny t (reg_ny t - 1);
    e.x <- reg_dx t;
    if walks_source block then set_asx t (reg_sx t);
    e.units <- row_units t block;
    if last then Done else Next (first, wait + row)
  end

(* LINE draws NX + 1 dots along its long side, the axis MAJ names, and moves
   along the other one each time the sum in ASX says so. The order of the end
   tests is the hardware's (openMSX executeLine): past the side of the screen
   the line ends after its dot, past the top it ends, past the bottom it goes
   on at the top. *)
let next_line_dot t e =
  let nx = reg_nx t and ny = reg_ny t in
  let counted_last () =
    let last = e.units = nx in
    e.units <- x_counter (e.units + 1);
    last || past_row t e.x
  in
  let past_top () =
    let dy = reg_dy t + dir_y t in
    set_dy t dy;
    dy < 0
  in
  let step_x () = e.x <- x_counter (e.x + dir_x t) in
  let short_side = t.cmd_asx < ny in
  let add_long () = set_asx t (t.cmd_asx + nx) and take_short () = set_asx t (t.cmd_asx - ny) in
  let next () = Next (Line_read, if short_side then line_unit + line_short_side else line_unit) in
  if arg t arg_maj then
    if past_top () then Done
    else begin
      if short_side then begin add_long (); step_x () end;
      take_short ();
      if counted_last () then Done else next ()
    end
  else begin
    step_x ();
    if counted_last () then Done
    else begin
      if short_side then add_long ();
      if short_side && past_top () then Done
      else begin take_short (); next () end
    end
  end

(* One VRAM access of the command, and what the engine does before the next. *)
let engine_step t e =
  let destination x = vram_addr t (arg t arg_mxd) x (reg_dy t) in
  let at_x () = destination e.x in
  let draw ~under color = draw_dot t (at_x ()) ~under e.x (logical_op t) color in
  let color = t.regs.(44) in
  match e.next with
  | Point_read ->
    t.regs.(44) <- command_point t (reg_sx t) (reg_sy t);
    Done
  | Pset_read -> Next (Pset_write (read_vram t (destination (reg_dx t))), read_to_write)
  | Pset_write under ->
    draw_dot t (destination (reg_dx t)) ~under (reg_dx t) (logical_op t) color;
    Done
  | Srch_read ->
    let same = command_point t t.cmd_asx (reg_sy t) = color land pixel_mask t in
    if same <> arg t arg_eq then begin
      t.cmd_bd <- true;
      Done
    end
    else begin
      set_asx t (t.cmd_asx + dir_x t);
      if past_row t t.cmd_asx then Done else Next (Srch_read, srch_unit)
    end
  | Line_read -> Next (Line_write (read_vram t (at_x ())), read_to_write)
  | Line_write under ->
    draw ~under color;
    next_line_dot t e
  | Hmmv_write ->
    write_vram t (at_x ()) color;
    next_unit t e Hmmv ~first:Hmmv_write ~wait:hmmv_unit ~row:hmmv_row
  | Hmmm_read ->
    let byte = read_vram t (vram_addr t (arg t arg_mxs) t.cmd_asx (reg_sy t)) in
    Next (Hmmm_write byte, read_to_write)
  | Hmmm_write byte ->
    write_vram t (at_x ()) byte;
    next_unit t e Hmmm ~first:Hmmm_read ~wait:hmmm_unit ~row:hmmm_row
  | Ymmm_read ->
    (* MXD picks the memory of both ends (openMSX executeYmmm). *)
    let byte = read_vram t (vram_addr t (arg t arg_mxd) e.x (reg_sy t)) in
    Next (Ymmm_write byte, read_to_write)
  | Ymmm_write byte ->
    write_vram t (at_x ()) byte;
    next_unit t e Ymmm ~first:Ymmm_read ~wait:ymmm_unit ~row:ymmm_row
  | Lmmv_read -> Next (Lmmv_write (read_vram t (at_x ())), read_to_write)
  | Lmmv_write under ->
    draw ~under color;
    next_unit t e Lmmv ~first:Lmmv_read ~wait:lmmv_unit ~row:lmmv_row
  | Lmmm_source ->
    Next (Lmmm_read (command_point t t.cmd_asx (reg_sy t)), lmmm_source_to_destination)
  | Lmmm_read source ->
    Next (Lmmm_write { source; under = read_vram t (at_x ()) }, read_to_write)
  | Lmmm_write { source; under } ->
    draw ~under source;
    next_unit t e Lmmm ~first:Lmmm_source ~wait:lmmm_unit ~row:lmmm_row

(* The place in its line of a tick that may be in the next. *)
let tick_in_line tick = tick mod Vdp_slots.ticks_per_line

let slot_table t =
  if t.regs.(1) land 0x40 = 0 || not t.in_display then Vdp_slots.screen_off
  else if t.regs.(8) land 0x02 <> 0 then Vdp_slots.sprites_off
  else Vdp_slots.sprites_on

(* The engine moves on from a slot that the CPU has taken. *)
let rec leave_cpu_slot table e =
  if List.mem e.at e.cpu_slots then begin
    e.at <- e.at + Vdp_slots.next_slot table ~tick:(tick_in_line e.at);
    leave_cpu_slot table e
  end

(* The engine makes the accesses due before the tick [upto] of the line. Its
   slots must not change between now and then. *)
let run_engine t ~upto =
  match t.engine with
  | None -> ()
  | Some e ->
    let table = slot_table t in
    let rec run () =
      if e.at < upto then
        match engine_step t e with
        | Done -> t.engine <- None
        | Next (next, wait) ->
          e.next <- next;
          e.at <- e.at + Vdp_slots.engine_slot table ~tick:(tick_in_line e.at) ~wait;
          leave_cpu_slot table e;
          run ()
    in
    run ();
    e.cpu_slots <- List.filter (fun slot -> slot >= upto) e.cpu_slots

(* The line is over: the engine's ticks count from the next one. *)
let engine_next_line t =
  Option.iter
    (fun e ->
      e.at <- e.at - Vdp_slots.ticks_per_line;
      e.cpu_slots <- List.map (fun slot -> slot - Vdp_slots.ticks_per_line) e.cpu_slots)
    t.engine

(* From a port access of the CPU to the VDP registering it (openMSX
   CPU_REQUEST_DELAY, measured). *)
let cpu_request_ticks = 29

(* A VRAM access of the CPU takes a slot from the engine. The access itself is
   done at once, and none is lost however close they come. *)
let cpu_takes_slot t =
  match t.engine with
  | None -> ()
  | Some e ->
    let table = slot_table t and request = now_tick t + cpu_request_ticks in
    let last = List.fold_left (fun _ slot -> Some (slot - request)) None e.cpu_slots in
    let taken = Vdp_slots.cpu_slots table ~tick:(tick_in_line request) ~last in
    e.cpu_slots <- e.cpu_slots @ List.map (( + ) request) taken;
    leave_cpu_slot table e

(* The ticks from the CMR write to the first access of a command, measured per
   command (openMSX CMD_START). *)
let point_start = 63
let lmmm_start = 64
let read_start = 88  (* LMMV, PSET and SRCH *)
let copy_start = 100  (* HMMM and YMMM *)
let write_start = 112  (* HMMV and LINE *)

let start_engine t first ~wait ~units =
  let now = now_tick t in
  let at = now + Vdp_slots.engine_slot (slot_table t) ~tick:(tick_in_line now) ~wait in
  t.engine <- Some { next = first; at; x = reg_dx t; units; cpu_slots = [] }

let start_block t block first ~wait =
  if walks_source block then set_asx t (reg_sx t);
  start_engine t first ~wait ~units:(row_units t block)

let command_running t = t.tx_active || Option.is_some t.engine

let end_command t =
  t.tx_active <- false;
  t.engine <- None

(* LMMC/HMMC 전송 한 바이트 — 전송 모드에서 R#44(CLR) 쓰기가 곧
   데이터다 (openMSX setCmdReg case 0x0C → executeLmmc/executeHmmc).
   HMMC 는 바이트 단위, LMMC 는 픽셀 단위 pset. *)
let tx_count = ref 0

let transfer_byte t v =
  incr tx_count;
  t.cmd_tr <- true; (* 다음 바이트 즉시 준비 *)
  let arg = t.regs.(45) in
  let dix = arg land 0x04 = 0 and diy = arg land 0x08 = 0 in
  let mxd = arg land 0x20 <> 0 in
  let op = t.regs.(46) land 0x0f in
  let ppb = pixels_per_byte t in
  if t.tx_hm then begin
    write_vram t (vram_addr t mxd t.tx_adx t.tx_dy) v;
    t.tx_adx <- t.tx_adx + ((if dix then 1 else -1) * ppb)
  end else begin
    pset t mxd t.tx_adx t.tx_dy op v;
    t.tx_adx <- t.tx_adx + (if dix then 1 else -1)
  end;
  t.tx_anx <- t.tx_anx - 1;
  if t.tx_anx = 0 then begin
    t.tx_dy <- t.tx_dy + (if diy then 1 else -1);
    set_dy t t.tx_dy;
    set_ny t (reg_ny t - 1);
    t.tx_adx <- t.tx_dx;
    t.tx_anx <- t.tx_nx;
    t.tx_ny <- t.tx_ny - 1;
    (* TR 은 다음 S#2 읽기에서 해제된다 — openMSX commandDone. *)
    if t.tx_ny = 0 then end_command t
  end

(* LMCM: VRAM 의 점을 CPU 가 S#7 로 읽는다. 시작할 때 첫 점이 R#44(COL)에
   들어오고, S#7 을 읽을 때마다 다음 점이 들어온다. 마지막 점이 COL 에
   들어오는 순간 CE 가 내려가고 TR 은 그 점을 읽을 때까지 남는다
   (openMSX startLmcm·executeLmcm·resetColor). tx_adx = ASX, tx_dx = SX,
   tx_dy = SY, tx_anx = 이 줄에 남은 점, tx_ny = 남은 줄. SY·NY 는 줄을 마칠
   때마다 레지스터에 되쓴다. *)
let lmcm_fetch t =
  t.regs.(44) <- command_point t t.tx_adx t.tx_dy;
  t.tx_adx <- t.tx_adx + dir_x t;
  t.tx_anx <- t.tx_anx - 1;
  if t.tx_anx = 0 then begin
    t.tx_dy <- t.tx_dy + dir_y t;
    set_sy t t.tx_dy;
    set_ny t (reg_ny t - 1);
    t.tx_adx <- t.tx_dx;
    t.tx_anx <- t.tx_nx;
    t.tx_ny <- t.tx_ny - 1;
    if t.tx_ny = 0 then end_command t
  end;
  set_asx t t.tx_adx

let lmcm_active t = t.tx_active && t.regs.(46) lsr 4 = 0xa

let start_command t =
  let cmr_v = t.regs.(46) in
  t.cmd_log <- (cmr_v, reg16 t 36 37, reg16 t 38 39, reg16 t 42 43) :: List.filteri (fun i _ -> i < 31) t.cmd_log;
  end_command t;
  if commands_enabled t then
    match cmr_v lsr 4 with
    | 0xA ->
      let reverse_x = arg t arg_dix in
      t.tx_active <- true;
      t.tx_hm <- false;
      t.tx_dx <- reg_sx t;
      t.tx_adx <- t.tx_dx;
      t.tx_nx <- clip_x t ~byte:false ~reverse:reverse_x ~x:t.tx_dx ~nx:(reg_nx t);
      t.tx_anx <- t.tx_nx;
      t.tx_dy <- reg_sy t;
      t.tx_ny <- clip_y ~reverse:(arg t arg_diy) ~y:t.tx_dy ~ny:(reg_ny t);
      t.cmd_tr <- true;
      lmcm_fetch t
    | (0xB | 0xF) as cmd ->
      t.tx_active <- true;
      t.tx_hm <- cmd = 0xF;
      t.tx_dx <- reg_dx t;
      t.tx_adx <- t.tx_dx;
      (* openMSX clipNX_1_byte / clipNX_1_pixel: 한 줄 폭을 넘는 NX 는
         잘린다 — HMMC 는 바이트 단위, LMMC 는 픽셀 단위. *)
      t.tx_nx <- clip_x t ~byte:t.tx_hm ~reverse:(arg t arg_dix) ~x:t.tx_dx ~nx:(reg_nx t);
      t.tx_anx <- t.tx_nx;
      t.tx_dy <- reg_dy t;
      t.tx_ny <- clip_y ~reverse:(arg t arg_diy) ~y:t.tx_dy ~ny:(reg_ny t);
      t.cmd_tr <- true;
      (* 발행 전 R#44 에 쓰인 첫 픽셀이 큐에 있으면 즉시 소비. *)
      if t.tx_pending then begin
        t.tx_pending <- false;
        transfer_byte t t.regs.(44)
      end
    | cmd ->
      t.cmd_tr <- false;
      (match cmd with
       | 4 -> start_engine t Point_read ~wait:point_start ~units:0
       | 5 -> start_engine t Pset_read ~wait:read_start ~units:0
       | 6 ->
         set_asx t (reg_sx t);
         start_engine t Srch_read ~wait:read_start ~units:0
       | 7 ->
         (* (NX - 1) >> 1 without a sign: NX = 0 gives all ones. *)
         set_asx t (((reg_nx t - 1) land 0xffffffff) lsr 1);
         start_engine t Line_read ~wait:write_start ~units:0
       | 8 -> start_block t Lmmv Lmmv_read ~wait:read_start
       | 9 -> start_block t Lmmm Lmmm_source ~wait:lmmm_start
       | 0xC -> start_block t Hmmv Hmmv_write ~wait:write_start
       | 0xD -> start_block t Hmmm Hmmm_read ~wait:copy_start
       | 0xE -> start_block t Ymmm Ymmm_read ~wait:copy_start
       | _ -> () (* 0-3: STOP *))

(* R#13 gives the ON period in its high digit and the OFF period in its low
   one, in tens of frames. A write starts over with the ON period; a period of
   0 is skipped, and the other then has no end (openMSX changeRegister). *)
let blink_frames t ~on =
  10 * (if on then t.regs.(13) lsr 4 else t.regs.(13) land 0x0f)

let restart_blink t =
  let on = blink_frames t ~on:true and off = blink_frames t ~on:false in
  t.phase <- { t.phase with blink_on = on > 0 };
  t.blink_count <- (if on > 0 && off > 0 then on else 0)

(* R#18 sets the line of the reset as long as that line has not come. A reset
   that a write would put behind stays where it is (openMSX
   scheduleLineCountReset). *)
let place_counter_reset t =
  let at = usual_reset + adjust_down t in
  if (t.frame_line, t.cycle_in_line) < (at, line_start_cycle) then t.counter_reset <- Some at

let reset_counter t =
  t.counter_reset <- None;
  t.line <- - reset_to_display t ~pal:(t.regs.(9) land 0x02 <> 0)

(* The field changes with every frame, the blink when its period is over. 50 or
   60 Hz counts from here for the length of the frame (openMSX frameStart). *)
let start_frame t =
  Vram_history.start_frame t.written_over;
  t.frame_line <- 0;
  t.pal <- t.regs.(9) land 0x02 <> 0;
  place_counter_reset t;
  let ends = t.blink_count = 1 in
  let blink_on = if ends then not t.phase.blink_on else t.phase.blink_on in
  t.phase <- { t.phase with blink_on; odd_field = not t.phase.odd_field };
  t.blink_count <- (if ends then blink_frames t ~on:blink_on else max 0 (t.blink_count - 1))

(* The bits that count from the next line on: the screen mode, blanking (R#1
   BL), sprites off (R#8 SPD) and the horizontal adjust (openMSX changeRegister
   calls syncAtNextLine for these). *)
let bits_at_line_start = function
  | 0 -> 0x0e
  | 1 -> 0x58
  | 8 -> 0x02
  | 18 -> 0x0f
  | _ -> 0

let start_line t =
  List.iter
    (fun (r, bits) -> t.regs.(r) <- t.regs.(r) land lnot (bits_at_line_start r) lor bits)
    t.waiting;
  t.waiting <- [];
  (* A mode without commands ends the running one as it starts (openMSX
     VDPCmdEngine::updateDisplayMode). *)
  if not (commands_enabled t) then end_command t

let write_reg t r v =
  let old = t.regs.(r) in
  let later = bits_at_line_start r in
  t.regs.(r) <- (old land later) lor (v land 0xff land lnot later);
  if later <> 0 then begin
    let others = List.remove_assoc r t.waiting in
    t.waiting <- (if (old lxor v) land later = 0 then others else (r, v land later) :: others)
  end;
  if r = 8 && (old lxor v) land vr_bit <> 0 then rewire_vram t ~vr:(v land vr_bit <> 0);
  if r = 44 then begin
    if lmcm_active t then ()
    else if t.tx_active then transfer_byte t v else t.tx_pending <- true
  end
  else if r = 46 then start_command t
  else if r = 13 then restart_blink t
  else if r = 18 then place_counter_reset t
  else if r = 16 then begin
    (* R#16 이 팔레트 인덱스를 다시 고르면 진행 중이던 첫 바이트는 버린다.
       흘러들면 다음 색의 채널이 한 칸 어긋난다. *)
    t.pal_first <- true
  end
  else if r = 0 && v land 0x10 = 0 then
    (* IE1 을 끄면 라인 인터럽트 플래그(S#1 bit0)도 지운다 — openMSX 가
       R#0 쓰기에서 irqHorizontal.reset() 하는 것과 같은 계약. 이 게이트가
       없으면 IE1=0 인 게임이 매 프레임 FH=1 을 읽는다 (룬마스터 II 의
       갤러리 핸들러가 5109 증가 경로를 영원히 건너뛰어 프리즈). *)
    t.status1 <- t.status1 land 0xfe

let set_reg t r v = if r < reg_count then write_reg t r v

let palette_rgb t i =
  if i land 0x10 = 0 then grb_to_rgb t.palette.(i land 15)
  else (0, 0, 0)

(* SCREEN8 스프라이트는 팔레트 레지스터를 쓰지 않고 고정 16색을 쓴다(GRB 각
   3비트). openMSX Renderer::GRAPHIC7_SPRITE_PALETTE 와 같은 값이다. *)
let graphic7_sprite_palette =
  [| 0x000; 0x002; 0x030; 0x032; 0x300; 0x302; 0x330; 0x332;
     0x472; 0x007; 0x070; 0x077; 0x700; 0x707; 0x770; 0x777 |]

(* SCREEN8 바이트(GGGRRRBB)의 파랑 2비트는 3비트 {b1, b0, b1 AND b0} 로 넓힌다
   (0, 2, 4, 7). openMSX SDLRasterizer PALETTE256 도 같다. *)
let graphic7_rgb byte =
  let g = (byte lsr 5) land 7 and r = (byte lsr 2) land 7 in
  let b2 = byte land 3 in
  let b = if b2 = 3 then 7 else b2 * 2 in
  grb_to_rgb ((g lsl 8) lor (r lsl 4) lor b)

let log_w t port a v =
  (* 전체 주소 = R#14<<14 | 래치 (0x98 데이터 쓰기 기준). *)
  let full =
    if port land 0xff = 0x98 then (((t.regs.(14) land 7) lsl 14) lor (a land 0x3fff))
    else a
  in
  t.wlog.(t.wlog_i land 65535) <- (port, full, v land 0xff);
  t.wlog_i <- t.wlog_i + 1

let cpu_addr t = physical_addr t (((t.regs.(14) land 7) lsl 14) lor t.addr)
let increment_addr t =
  t.addr <- (t.addr + 1) land 0x3fff;
  if t.addr = 0 && t.regs.(0) land 0x0c <> 0 then
    t.regs.(14) <- (t.regs.(14) + 1) land 7
let prefetch t =
  cpu_takes_slot t;
  t.read_buf <- read_vram t (cpu_addr t);
  increment_addr t

(* Port 0x99 takes two bytes, and the VDP drops a first byte left waiting
   when the CPU writes port 0x98 or reads port 0x98 or 0x99 (openMSX
   VDP::writeIO case 0 and VDP::readIO clear registerDataStored). The next
   0x99 byte is then a first byte again.

   Ports 0x99, 0x9A and 0x9B share one latch, as in openMSX: a byte written to
   one of them between the two bytes of another takes the first one's place. *)
let io_write t ~port v =
  log_w t (port land 0xff) t.addr v;
  match port with
  | 0x98 ->
    cpu_takes_slot t;
    write_vram t (cpu_addr t) v;
    t.read_buf <- v land 0xff;
    increment_addr t;
    t.latch_first <- true
  | 0x99 ->
    if t.latch_first then begin
      t.data_latch <- v land 0xff;
      t.latch_first <- false
    end else begin
      let b2 = v land 0xff in
      if b2 land 0x80 <> 0 then begin
        (* 레지스터 쓰기: 첫 바이트가 값, 둘째가 0x80|번호. bit 6 도 서
           있으면(0xC0-0xFF) 레지스터 쓰기가 아니다 — openMSX VDP::writeIO
           는 V9938 에서 이 경우를 아무것도 하지 않는다(SNOW26 데모). *)
        if b2 land 0x40 = 0 then set_reg t (b2 land 0x3f) t.data_latch
      end else begin
        t.addr <- ((b2 land 0x3f) lsl 8) lor t.data_latch;
        t.write_mode <- b2 land 0x40 <> 0;
        if not t.write_mode then prefetch t
      end;
      t.latch_first <- true
    end
  | 0x9A ->
    (* V9938 palette bytes: 0RRR0BBB, then 00000GGG. *)
    if t.pal_first then begin
      t.data_latch <- v land 0xff;
      t.pal_first <- false
    end else begin
      let lo = t.data_latch in
      let r = (lo lsr 4) land 7 and b = lo land 7 in
      let g = v land 7 in
      let idx = t.regs.(16) land 0x0f in
      t.palette.(idx) <- (g lsl 8) lor (r lsl 4) lor b;
      t.regs.(16) <- (idx + 1) land 0x0f;
      t.pal_first <- true
    end
  | 0x9B ->
    (* 간접 레지스터 쓰기: R#17 이 포인터, bit7=1 이면 증가 금지. *)
    t.data_latch <- v land 0xff;
    let p = t.regs.(17) in
    set_reg t (p land 0x3f) v;
    if p land 0x80 = 0 then t.regs.(17) <- (p + 1) land 0x3f
  | _ -> ()

(* 스프라이트 모드: SCREEN1~3 은 모드 1, SCREEN4~7 은 모드 2, 텍스트는 없다. *)
let sprite_mode t =
  match display_mode t with
  | Graphic1 | Graphic2 | Multicolor -> Some Sprites.Mode1
  | Graphic3 | Graphic4 | Graphic5 | Graphic6 | Graphic7 -> Some Sprites.Mode2
  | Text1 | Text2 | Undefined _ -> None

let sprite_env t mode =
  { Sprites.regs = t.regs;
    vr = (fun a -> Char.code (Bytes.get t.vram (physical_addr t a)));
    mode }

(* In each line the VDP looks for the sprites of the next one, from the line
   above the display on. None with the screen or the sprites off. *)
let next_line_sprites t =
  match sprite_mode t with
  | Some mode when t.in_display && t.regs.(1) land 0x40 <> 0 && t.regs.(8) land 0x02 = 0 ->
    Some
      (Sprites.check (sprite_env t mode) ~opaque0:(t.regs.(8) land 0x20 <> 0) ~line:(t.line + 1))
  | _ -> None

(* S#0: F, 5S (the ninth sprite in mode 2) and C, and in the low five bits the
   number of the sprite that 5S is about or, without it, of the last one the VDP
   has read. 5S waits until F is read. *)
let s0_f = 0x80
let s0_5s = 0x40
let s0_c = 0x20

let tell_fifth t sprite =
  if t.status0 land (s0_f lor s0_5s) = 0 && not t.fifth_told then begin
    t.status0 <- s0_5s lor (t.status0 land s0_c) lor sprite;
    true
  end
  else false

(* S#3 to S#6 count from a place outside the picture. *)
let collision_x_offset = 12
let collision_y_offset = 8

let tell_collision t x =
  if t.status0 land s0_c = 0 && not t.collision_told then begin
    t.status0 <- t.status0 lor s0_c;
    t.collision_x <- x + collision_x_offset;
    t.collision_y <- t.line + collision_y_offset;
    true
  end
  else false

(* The end of a line (openMSX SpriteChecker::updateSprites1 and 2). *)
let check_sprites t =
  Option.iter
    (fun (found : Sprites.check) ->
      Option.iter (fun sprite -> ignore (tell_fifth t sprite)) found.over;
      if t.status0 land s0_5s = 0 then
        t.status0 <- t.status0 land (s0_f lor s0_c) lor min 31 found.stop;
      Option.iter (fun x -> ignore (tell_collision t x)) found.collision)
    (next_line_sprites t);
  t.fifth_told <- false;
  t.collision_told <- false

(* Within a line 5S comes once the VDP has read the Y of its sprite, one every 32
   ticks, and C five dots behind the place of the collision (measured, openMSX
   SpriteChecker::checkStatusEarly). *)
let fifth_tick t sprite =
  let first_read =
    match display_mode t with
    | Graphic4 | Graphic5 | Graphic6 | Graphic7 -> 182
    | Text1 | Text2 | Multicolor | Graphic1 | Graphic2 | Graphic3 | Undefined _ -> 226
  in
  first_read + (32 * sprite) + 6

let ticks_per_dot = 4
let collision_tick t x = left_edge t + ((x + 5) * ticks_per_dot)

let check_sprites_so_far t =
  Option.iter
    (fun (found : Sprites.check) ->
      let now = now_tick t in
      Option.iter
        (fun sprite ->
          if now >= fifth_tick t sprite && tell_fifth t sprite then t.fifth_told <- true)
        found.over;
      Option.iter
        (fun x ->
          if now >= collision_tick t x && tell_collision t x then t.collision_told <- true)
        found.collision)
    (next_line_sprites t)

let io_read t ~port =
  match port with
  | 0x98 ->
    let v = t.read_buf in
    prefetch t;
    t.latch_first <- true;
    v
  | 0x99 ->
    let s =
      match t.regs.(15) land 0x0f with
      | 0 ->
        check_sprites_so_far t;
        let x = t.status0 in
        t.status0 <- x land 0x1f;
        x
      | 1 when line_interrupts t ->
        let x = t.status1 in
        t.status1 <- 0;
        x
      | 1 -> Bool.to_int (after_matched_line t)
      | 2 ->
        (* TR: 전송 가능. CPU 동기 전송은 엔진 속도를 모델하지 않아 전송 중엔
           언제나 받을 수 있다 — 읽어도 유지. 완료 직후에는 한 번 1을 보여주고
           해제한다 (openMSX commandDone: "TR is reset when S#2 is
           read next") — 완료 감지는 그다음 읽기부터 TR=0 && CE=0. *)
        let v =
          ((if command_running t then 1 else 0)
           lor (if t.cmd_tr || t.tx_active then 0x80 else 0)
           lor (if vertical_retrace t then 0x40 else 0)
           lor (if horizontal_retrace t then 0x20 else 0))
          lor (if t.cmd_bd then 0x10 else 0)
          lor (if t.phase.odd_field then 0x02 else 0)
          lor 0x0c
        in
        if not t.tx_active then t.cmd_tr <- false;
        v
      | 3 -> t.collision_x land 0xff
      | 4 -> (t.collision_x asr 8) land 0xff lor 0xfe
      | 5 ->
        let v = t.collision_y land 0xff in
        t.collision_x <- 0;
        t.collision_y <- 0;
        v
      | 6 -> (t.collision_y asr 8) land 0xff lor 0xfc
      | 7 ->
        let v = t.regs.(44) in
        if lmcm_active t then lmcm_fetch t else t.cmd_tr <- false;
        v
      | 8 -> t.cmd_asx land 0xff
      | 9 ->
        t.cmd_bd <- false;
        ((t.cmd_asx lsr 8) land 1) lor 0xfe
      | _ -> 0xff
    in
    t.latch_first <- true;
    s
  | _ -> 0xff

(* 표시가 시작되는 순간에 쓴 값까지 그 줄에 들어간다. *)
let capture_cycle t = (left_edge t / ticks_per_cycle) + 1

let capture_line t =
  let store y =
    if y >= 0 && y < max_snap_lines then begin
      Array.blit t.regs 0 t.line_regs (y * reg_count) reg_count;
      Array.blit t.palette 0 t.line_pal (y * 16) 16;
      t.line_phase.(y) <- t.phase;
      t.line_writes.(y) <- Vram_history.written t.written_over;
      t.line_seen.(y) <- true
    end
  in
  let y = t.line + t.phase.down in
  (* The border above a lowered picture gets the registers of display line 0:
     the VDP draws it before, when the last picture may not have been read. *)
  for y = (if t.line = 0 then min 0 y else y) to y do store y done

(* 모든 표시 줄을 지금 값으로 채운다 — 상태 복원 직후. *)
let fill_all_lines t =
  for y = 0 to max_snap_lines - 1 do
    Array.blit t.regs 0 t.line_regs (y * reg_count) reg_count;
    Array.blit t.palette 0 t.line_pal (y * 16) 16;
    t.line_phase.(y) <- t.phase;
    t.line_writes.(y) <- Vram_history.written t.written_over;
    t.line_seen.(y) <- true
  done

let advance t ~cycles =
  (* 표시 시작을 지나면 그 줄의 레지스터를 잡고, 오른쪽 가장자리를 지날 때 줄
     인터럽트 줄이면 S#1 bit0 을 세운다. FH 플래그는 IE1(R#0 bit4) 이 켜져
     있을 때만 래치된다 — V9938 정본(openMSX execHScan: "if (controlRegs[0] &
     0x10)"). IE1 없이도 세우면 IE1=0 으로 라인 인터럽트를 쓰지 않는 게임이
     매 프레임 S#1 읽기에서 1 을 본다. 비교 줄은 R#19 - R#23 (openMSX
     scheduleHScan: 표시 줄 카운터가 R#19 - R#23 과 같을 때). 테두리 줄에서도
     같으면 선다. *)
  let line_events ~from ~upto =
    let passes cycle = from < cycle && upto >= cycle in
    if passes (capture_cycle t) then capture_line t;
    if
      passes (cycle_at (right_edge t))
      && line_interrupts t
      && t.line = matched_line t
    then t.status1 <- t.status1 lor 1
  in
  let next_line () =
    check_sprites t;
    t.cycle_in_line <- 0;
    engine_next_line t;
    t.line <- t.line + 1;
    t.frame_line <- t.frame_line + 1;
    if t.frame_line = frame_lines t then start_frame t;
    if t.line = 0 then t.phase <- { t.phase with down = t.frame_line - usual_place t }
  in
  let rec run left =
    if left > 0 then begin
      let from = t.cycle_in_line in
      (* The engine has one table of slots up to here, and the registers it
         reads keep their values. What it writes after the line is captured is
         not in the line. *)
      let until =
        if from < line_start_cycle then line_start_cycle
        else if from < slots_cycle then slots_cycle
        else if from < border_cycle then border_cycle
        else if from < capture_cycle t then capture_cycle t
        else cycles_per_line
      in
      let upto = min until (from + left) in
      run_engine t ~upto:(upto * ticks_per_cycle);
      t.cycle_in_line <- upto;
      if upto = line_start_cycle then begin
        start_line t;
        if t.counter_reset = Some t.frame_line then reset_counter t
      end;
      (* The slots change with the sprite fetch, which starts in the line before
         display line 0 (openMSX execSlotTableStart, execSlotTableEnd). When R#9
         LN makes the display end behind the beam, it does not. *)
      if upto = slots_cycle then
        if t.line = -1 then t.in_display <- true
        else if t.line = visible_lines t then t.in_display <- false;
      if upto = border_cycle && t.line = visible_lines t then begin
        t.in_display <- false;
        t.status0 <- t.status0 lor 0x80
      end;
      line_events ~from ~upto;
      if upto = cycles_per_line then next_line ();
      run (left - (upto - from))
    end
  in
  run cycles

(* CPU 가 VBlank 인터럽트를 받으면 상태 레지스터 선택(R#15)을 0 으로 되돌린다.
   BIOS KEYINT 는 `in a,(0x99)` 후 `jp p,int_end` 로 VBlank 플래그(S#0 bit7)를
   검사하는데, 게임이 S#1 선택(R#15=1)을 남긴 채 인터럽트가 걸리면 KEYINT 는
   S#1 을 읽고 스캔 없이 종료한다 — 키가 영원히 KEYBUF 에 들어가지 않는다(룬
   마스터 1 의 CONIN 이 비는 경로). 받는 시점에 되돌리므로 DI 구간에서 S#2 를
   고른 채 VBlank 가 지나가도 선택은 그대로다(MSXgl 의 CE 대기 루프). *)
let interrupt_accepted t = if t.status0 land 0x80 <> 0 then t.regs.(15) <- 0

let int_active t =
  let ie0 = t.regs.(1) land 0x20 <> 0 and ie1 = t.regs.(0) land 0x10 <> 0 in
  (t.status0 land 0x80 <> 0 && ie0) || (t.status1 land 1 <> 0 && ie1)

let blanked t = t.regs.(1) land 0x40 = 0
let vram t = t.vram
let tx_state t = (t.tx_active, !tx_count, t.tx_ny, t.tx_anx, t.tx_dy)
let cmd_history t = List.rev t.cmd_log
let regs t = t.regs
let status0 t = t.status0
let line_now t = (t.line, t.cycle_in_line)
let is_pal t = t.pal
let cycles_to_frame_end t =
  ((frame_lines t - t.frame_line) * cycles_per_line) - t.cycle_in_line

let write_log t =
  let n = min t.wlog_i 65536 in
  let out = ref [] in
  for k = 1 to n do
    out := t.wlog.((t.wlog_i - k) land 65535) :: !out
  done;
  !out

(* 모드 판정 (V9938 모드표: M5=R0bit3, M4=R0bit2, M3=R0bit1,
   M2=R1bit3, M1=R1bit4). G4 비트맵 = MSX2 SCREEN5 (M4+M3),
   베이스는 R#2 의 A16/A15 (bit6/5) × 32K — 하위 5비트는 11111 이어야 모든
   줄이 보인다 ([bitmap_vram_line]). *)
let mode_text t = t.regs.(1) land 0x10 <> 0
(* 타일 렌더러의 G2 계열: SCREEN2(M3) 와 SCREEN4(M4) 는 패턴·컬러 테이블
   배치가 같고(1/3 씩 세 덩어리, 행마다 컬러 한 바이트), 스프라이트만
   모드 1 대 모드 2 로 갈린다. *)
let mode_g2 t =
  let m = t.regs.(0) land 0x0e in
  not (mode_text t) && (m = 0x02 || m = 0x04)
(* G4(SCREEN5) 는 M5 가 꺼져 있다 — 0x06 마스크만으론 SCREEN8(M5+M4+M3,
   R0=0x0E) 도 걸려버린다. *)
let mode_s5 t =
  not (mode_text t) && t.regs.(0) land 0x08 = 0 && t.regs.(0) land 0x06 = 0x06

(* SCREEN6/7/8 — 512폭 비트맵 계열(GRAPHIC 5/6/7). R0 bit3 이 이 셋의
   공통 비트(GRAPHIC 4 는 bit3=0 이라 mode_s5 가 먼저 잡는다). *)
let mode_bitmap_hi t = not (mode_text t) && t.regs.(0) land 0x08 <> 0

let vram_read t addr = Char.code (Bytes.get t.vram (addr land vram_space))

(* 스프라이트 그리기. 모드·줄 선택·패턴 기하는 [Sprites] 가 정한다 — 한 줄에
   모드 1 은 4개, 모드 2 는 8개까지 보이고 번호가 낮은 쪽이 위다. SPD(R#8
   bit1)가 켜지면 그리지 않는다. [dot] 은 스프라이트 점 하나가 화면 픽셀로
   바뀌는 방식이다. *)
type sprite_dot =
  | One  (* 256폭 모드: 점 하나가 픽셀 하나 *)
  | Same_pair  (* SCREEN7: 같은 색 픽셀 둘 *)
  | Split_pair
      (* SCREEN6: 4색 모드라 색 코드를 둘로 쪼갠다 — 왼쪽 픽셀은 윗 2비트,
         오른쪽 픽셀은 아랫 2비트가 팔레트 항목이다
         (openMSX SpriteConverter::drawMode2 GRAPHIC5). *)

let render_sprites t ~lo ~hi ~dot put =
  match sprite_mode t with
  | Some mode when t.regs.(8) land 0x02 = 0 ->
      let e = sprite_env t mode in
      let opaque0 = t.regs.(8) land 0x20 <> 0 in
      let indices = Sprites.entries e in
      let px = Array.make 256 (-1) in
      for line = lo to hi - 1 do
        let rows = Sprites.displayed e indices line in
        if rows <> [] then begin
          Sprites.paint e ~opaque0 rows px;
          for x = 0 to 255 do
            let c = px.(x) in
            if c >= 0 then
              match dot with
              | One -> put x line c
              | Same_pair ->
                  put (x * 2) line c;
                  put ((x * 2) + 1) line c
              | Split_pair ->
                  put (x * 2) line (c lsr 2);
                  put ((x * 2) + 1) line (c land 3)
          done
        end
      done
  | _ -> ()

(* Every mode has the lines R#9 LN selects. *)
let dims_of t =
  let width =
    match display_mode t with
    | Text2 -> 512
    | Graphic4 | Graphic5 | Graphic6 | Graphic7 -> (bitmap_layout t).width
    | Text1 | Multicolor | Graphic1 | Graphic2 | Graphic3 | Undefined _ -> 256
  in
  (width, visible_lines t)

(* A byte of a character table, as openMSX VRAMWindow::readNP finds it:
   [base] is the register with the address bits it does not hold set, and
   [index] an offset of [bits] bits. Where the two overlap the register masks
   the offset. *)
let table_byte t ~base ~bits index =
  Char.code (Bytes.get t.vram (base land ((lnot 0 lsl bits) lor index) land address_mask t))

let name_base t = ((t.regs.(2) land 0x7f) lsl 10) lor 0x3ff
let pattern_base t = ((t.regs.(4) land 0x3f) lsl 11) lor 0x7ff
let colour_base t = ((t.regs.(10) land 0x07) lsl 14) lor (t.regs.(3) lsl 6) lor 0x3f

(* TEXT1 and TEXT2 show characters of 6 dots, 40 or 80 to a row. The first is 9
   dots in from where the other modes start, counted 256 to a line; R#7 colours
   what the row leaves (openMSX getLeftSprites on a V99x8). R#23 moves the dots
   inside a row, not the rows (PixelRenderer::draw). [put] draws a dot in a
   colour of the palette, and [put_px] one whose colour 0 shows the backdrop. *)
let text_left = 9
let character_dots = 6

(* The names of TEXT2 fill a 4K table, and those of the other modes the last K of
   one (openMSX renderText1, renderText2). *)
let first_name t = if display_mode t = Text2 then 0 else 0xc00

(* The name at [place], counted along the rows. *)
let name_at t ~first place =
  table_byte t ~base:(name_base t) ~bits:12 ((first + place) land 0xfff)

let draw_text t ~put ~put_px ~w ~lo ~hi =
  let r = t.regs in
  let patterns = pattern_base t and marks = colour_base t in
  let wide = display_mode t = Text2 in
  let columns = if wide then 80 else 40 in
  let left = if wide then 2 * text_left else text_left in
  let first = first_name t in
  let ink = (r.(7) lsr 4, r.(7) land 0x0f) in
  (* A character TEXT2 marks in the colour table takes R#12 while R#13 blinks
     ON, straight from the palette; colour 0 on it shows its background
     (openMSX renderText2). *)
  let marked_ink =
    let back = r.(12) land 0x0f in
    ((if r.(12) lsr 4 = 0 then back else r.(12) lsr 4), back)
  in
  let blinks = wide && t.phase.blink_on in
  for y = lo to hi - 1 do
    for x = 0 to left - 1 do put_px x y (snd ink) done;
    for x = left + (columns * character_dots) to w - 1 do put_px x y (snd ink) done;
    let row = y / 8 and dot_row = (y + r.(23)) land 7 in
    for column = 0 to columns - 1 do
      let place = (row * columns) + column in
      let name = name_at t ~first place in
      let dots = table_byte t ~base:patterns ~bits:11 ((name * 8) + dot_row) in
      let marked =
        blinks
        && table_byte t ~base:marks ~bits:9 (place / 8) land (0x80 lsr (place land 7)) <> 0
      in
      let put, (fore, back) = if marked then (put, marked_ink) else (put_px, ink) in
      for dot = 0 to character_dots - 1 do
        put (left + (column * character_dots) + dot) y
          (if dots land (0x80 lsr dot) <> 0 then fore else back)
      done
    done
  done

(* The line of VRAM a bitmap mode shows on the scrolled display line [dy]
   (openMSX SDLRasterizer::drawDisplay). R#2 masks it: bits 6 and 5 are the
   page, and bits 4-0 are set to show every line. SCREEN 7 and 8 have two pages
   and drop bit 6. An odd page is shown in every field, or in the odd ones with
   R#9 EO, and gives way to the even one below it while R#13 blinks ON
   (getEvenOddMask). *)
let bitmap_vram_line t ~planar dy =
  let odd_page =
    (t.regs.(9) land 0x04 = 0 || t.phase.odd_field) && not t.phase.blink_on
  in
  let page = (if planar then 0 else 0x200) lor (if odd_page then 0x100 else 0) in
  (((t.regs.(2) land 0x7f) lsl 3) lor 7) land (page lor dy)

(* 줄 [lo, hi) 를 t 의 레지스터·팔레트로 img 에 그린다. 모드·해상도는 호출자가
   정한 w, h 와 같아야 한다. *)
let set_dot img ~w x y (r, g, b) =
  let i = ((y * w) + x) * 3 in
  Bytes.set img i (Char.chr r);
  Bytes.set img (i + 1) (Char.chr g);
  Bytes.set img (i + 2) (Char.chr b)

(* The colour of the border and of a blanked line at native dot [x]: SCREEN 8
   takes R#7 as a colour, and SCREEN 6 has one for the even dots and one for
   the odd ones (openMSX SDLRasterizer::getBorderColors). *)
let border_rgb t x =
  let r7 = t.regs.(7) in
  match display_mode t with
  | Graphic7 -> graphic7_rgb r7
  | Graphic5 -> palette_rgb t (if x land 1 = 0 then (r7 lsr 2) land 3 else r7 land 3)
  | Text1 | Text2 | Multicolor | Graphic1 | Graphic2 | Graphic3 | Graphic4
  | Graphic6 | Undefined _ -> palette_rgb t (r7 land 0x0f)

(* 표시 줄 [lo, hi) 를 화면에서 [right] 점, [down] 줄 옮긴 자리에 그린다. *)
let render_lines t img ~w ~right ~down ~lo ~hi =
  let set x y rgb =
    let x = x + right in
    if x >= 0 && x < w then set_dot img ~w x (y + down) rgb
  in
  let put x y c = set x y (palette_rgb t c) in
  (* 타일·비트맵·텍스트 픽셀의 컬러 0 은 R#8 bit5(TP)=0 이면 R#7 하위 4비트가
     가리키는 백드롭 색이다. 텍스트와 SCREEN3 은 TP 와 무관하게 늘 백드롭이다
     (openMSX issue #2218 의 실기 측정). SCREEN8 은 TP 를 쓰지 않아 이 함수를
     거치지 않는다. SCREEN6(2비트 픽셀)은 R#7 을 두 팔레트 번호로 나눠
     짝수·홀수 픽셀에 하나씩 쓴다(openMSX SDLRasterizer::precalcColorIndex0). *)
  let backdrop = t.regs.(7) land 0x0f in
  let mode_now = display_mode t in
  let tp_clear = mode_text t || mode_now = Multicolor || t.regs.(8) land 0x20 = 0 in
  let put_px x y c =
    let c =
      if c <> 0 || not tp_clear then c
      else
        match mode_now with
        | Graphic5 -> if x land 1 = 0 then backdrop lsr 2 else backdrop land 3
        | _ -> backdrop
    in
    put x y c
  in
  if blanked t then ()
  else begin
    let vr addr = Char.code (Bytes.get t.vram (addr land address_mask t)) in
    let r = t.regs in
    if mode_s5 t || mode_bitmap_hi t then begin
      let layout = bitmap_layout t in
      for y = lo to hi - 1 do
        let vy = bitmap_vram_line t ~planar:layout.planar ((y + r.(23)) land 255) in
        for x = 0 to w - 1 do
          let color = point t false x vy in
          (* SCREEN8 byte = GGGRRRBB, one byte per native pixel. *)
          if mode_now = Graphic7 then set x y (graphic7_rgb color)
          else put_px x y color
        done
      done;
      let put_sprite =
        if mode_now = Graphic7 then
          fun x y c -> set x y (grb_to_rgb graphic7_sprite_palette.(c land 15))
        else put
      in
      let dot =
        match display_mode t with
        | Graphic5 -> Split_pair
        | Graphic6 -> Same_pair
        | _ -> One
      in
      render_sprites t ~lo ~hi ~dot put_sprite
    end
    else if mode_text t then draw_text t ~put ~put_px ~w ~lo ~hi
    else if mode_now = Multicolor then begin
      (* SCREEN3: 64×48 블록, 블록 하나는 4×4 픽셀. 이름 하나가 패턴 8바이트를
         고르고, 블록 줄 (y >> 2) mod 8 번째 바이트의 윗 니블이 왼쪽 블록,
         아랫 니블이 오른쪽 블록의 색이다 (openMSX
         CharacterConverter::renderMulti). 패턴 주소는 G1 처럼 R#4 로 만든다. *)
      let nt = (r.(2) land 0x7f) lsl 10 in
      let pt_base = ((r.(4) land 0x3f) lsl 11) lor 0x7ff in
      for y = lo to hi - 1 do
        (* R#23 은 줄을 256 으로 감아 옮긴다. 이름 행은 줄 / 8, 블록 줄은
           (줄 / 4) mod 8 이다. *)
        let dy = (y + r.(23)) land 255 in
        let row = dy lsr 3 and block_row = (dy lsr 2) land 7 in
        for col = 0 to 31 do
          let name = vr (nt + (row * 32) + col) in
          let bits =
            vr (pt_base land ((lnot 0 lsl 11) lor (name lsl 3) lor block_row)) in
          for px = 0 to 3 do
            let x = (col * 8) + px in
            put_px x y ((bits lsr 4) land 0xf);
            put_px (x + 4) y (bits land 0xf)
          done
        done
      done;
      render_sprites t ~lo ~hi ~dot:One put
    end
    else begin
      let g2 = mode_g2 t in
      let nt = (r.(2) land 0x7f) lsl 10 in
      (* 패턴/컬러 주소 = base land index (openMSX VRAMWindow::readNP).
         base 는 레지스터를 제자리에 두고 안 쓰는 하위 비트를 1 로 채운 값,
         index 는 안 쓰는 상위 비트를 1 로 채운 값이다. G2 의 index 는
         13비트(third<<11 | name<<3 | 행) 라 R#3 bits0-6 과 R#4 bits0-1 이
         index 상위 비트의 AND 마스크가 된다 — TMS 시절 미러 트릭이 여기서
         나온다. G2 는 컬러도 패턴처럼 행마다 한 바이트다. G1 은 패턴
         11비트(name<<3 | 행), 컬러 5비트(name>>3). *)
      let pt_base = ((r.(4) land 0x3f) lsl 11) lor 0x7ff in
      let ct_base = ((r.(10) land 0x07) lsl 14) lor (r.(3) lsl 6) lor 0x3f in
      for y = lo to hi - 1 do
        (* R#23 은 줄을 256 으로 감아 옮긴다. 24 행 밖(24..31)은 이름
           테이블 뒤쪽 바이트를 그대로 읽는다 (openMSX getNamePtr). *)
        let dy = (y + r.(23)) land 255 in
        let row = dy lsr 3 and py = dy land 7 in
        let third = row lsr 3 in
        for col = 0 to 31 do
          let name = vr (nt + (row * 32) + col) in
          let pat_addr, col_addr =
            if g2 then begin
              let index = (lnot 0 lsl 13) lor (third lsl 11) lor (name lsl 3) lor py in
              (pt_base land index, ct_base land index)
            end
            else
              ( pt_base land ((lnot 0 lsl 11) lor (name lsl 3) lor py),
                ct_base land ((lnot 0 lsl 6) lor (name lsr 3)) )
          in
          let bits = vr pat_addr in
          let col_byte = vr col_addr in
          let fg = (col_byte lsr 4) land 0xf and bg = col_byte land 0xf in
          for px = 0 to 7 do
            let x = (col * 8) + px in
            if (bits lsr (7 - px)) land 1 = 1 then put_px x y fg else put_px x y bg
          done
        done
      done;
      render_sprites t ~lo ~hi ~dot:One put
    end
  end

let line_seen t y = y < max_snap_lines && t.line_seen.(y)

(* 줄 y 의 레지스터·팔레트를 가진 VDP 사본. 한 번도 잡히지 않은 줄은 지금 값이다.
   VRAM 은 지금 것을 공유한다 (읽기만 한다). *)
let line_view t y =
  if line_seen t y then
    { t with
      regs = Array.sub t.line_regs (y * reg_count) reg_count;
      palette = Array.sub t.line_pal (y * 16) 16;
      phase = t.line_phase.(y) }
  else begin
    let now = { t with regs = Array.copy t.regs; palette = Array.copy t.palette } in
    start_line now;
    now
  end

(* The write that came next when line [y] was shown *)
let next_write t y =
  if line_seen t y then t.line_writes.(y) else Vram_history.written t.written_over

let same_line_state t a b =
  if not (line_seen t a && line_seen t b) then not (line_seen t a || line_seen t b)
  else begin
    let eq =
      ref (t.line_phase.(a) = t.line_phase.(b) && t.line_writes.(a) = t.line_writes.(b))
    in
    for i = 0 to reg_count - 1 do
      if t.line_regs.((a * reg_count) + i) <> t.line_regs.((b * reg_count) + i) then eq := false
    done;
    for i = 0 to 15 do
      if t.line_pal.((a * 16) + i) <> t.line_pal.((b * 16) + i) then eq := false
    done;
    !eq
  end

(* The first line says how many lines there are. Each has the dots of its own
   mode, and the picture is as wide as the widest. *)
let frame_dims t =
  let _, h = dims_of (line_view t 0) in
  let width y = fst (dims_of (line_view t y)) in
  (Seq.fold_left (fun widest y -> max widest (width y)) 0 (Seq.init h Fun.id), h)

(* 화면 줄 [lo, hi) — 상태가 같은 줄 묶음 — 를 그린다. *)
let render_rows t img ~w ~h ~lo ~hi =
  let down = t.phase.down and right = adjust_right t * (w / 256) in
  let first = max 0 (lo - down) and last = min h (hi - down) in
  if blanked t || right <> 0 || first + down > lo || last + down < hi then
    for y = lo to hi - 1 do
      for x = 0 to w - 1 do set_dot img ~w x y (border_rgb t x) done
    done;
  render_lines t img ~w ~right ~down ~lo:first ~hi:last

let frame_rgb t =
  let w, h = frame_dims t in
  let img = Bytes.make (w * h * 3) '\000' in
  (* Lines half as wide as the picture are drawn here, and every dot goes into it
     twice. *)
  let narrow = lazy (Bytes.make (w / 2 * h * 3) '\000') in
  let rec groups lo =
    if lo >= h then []
    else begin
      let hi = ref (lo + 1) in
      while !hi < h && same_line_state t lo !hi do incr hi done;
      (lo, !hi) :: groups !hi
    end
  in
  (* The lines shown last come first, and the writes since are taken back on the
     way to those shown before. *)
  let vram = Bytes.copy t.vram in
  let draw from (lo, hi) =
    let until = next_write t lo in
    Vram_history.take_back t.written_over vram ~from ~until;
    let v = { (line_view t lo) with vram } in
    let own, _ = dims_of v in
    if own = w then render_rows v img ~w ~h ~lo ~hi
    else begin
      let narrow = Lazy.force narrow in
      render_rows v narrow ~w:own ~h ~lo ~hi;
      for dot = lo * w to (hi * w) - 1 do
        Bytes.blit narrow (dot / 2 * 3) img (dot * 3) 3
      done
    end;
    until
  in
  ignore
    (List.fold_left draw
       (Vram_history.written t.written_over)
       (List.sort (fun (a, _) (b, _) -> compare (next_write t b) (next_write t a)) (groups 0)));
  Bytes.to_string img

let write_state w t =
  State_codec.put_int_array w t.regs;
  State_codec.put_bytes w t.vram;
  State_codec.put_int_array w t.palette;
  State_codec.put_bool w (not t.pal_first);
  if not t.pal_first then State_codec.put_int w t.data_latch;
  State_codec.put_int w t.addr;
  State_codec.put_int w t.data_latch;
  State_codec.put_int w t.read_buf;
  State_codec.put_int w t.pal_idx;
  State_codec.put_int w t.status0;
  State_codec.put_int w t.status1;
  (* An NTSC line as it is, and a PAL line after those: the frame's own setting,
     not R#9, which is the next one's. The lines above the picture count on from
     the last one here. [write_frame] has the exact place. *)
  let line = min (frame_lines t - 1) (if t.line < 0 then t.line + frame_lines t else t.line) in
  State_codec.put_int w (if t.pal then ntsc_lines + line else line);
  State_codec.put_int w t.cycle_in_line;
  State_codec.put_int w t.tx_dx;
  State_codec.put_int w t.tx_adx;
  State_codec.put_int w t.tx_anx;
  State_codec.put_int w t.tx_nx;
  State_codec.put_int w t.tx_dy;
  State_codec.put_int w t.tx_ny;
  State_codec.put_bool w t.write_mode;
  State_codec.put_bool w t.latch_first;
  (* An interrupt request nothing ever read: S#0 F, S#1 FH and their enable bits
     are the interrupt line ([int_active]). The layout keeps its place. *)
  State_codec.put_bool w false;
  State_codec.put_bool w (command_running t);
  State_codec.put_bool w t.tx_active;
  State_codec.put_bool w t.tx_hm;
  State_codec.put_bool w t.cmd_tr;
  State_codec.put_bool w t.tx_pending

let write_blink w t =
  State_codec.put_bool w t.phase.blink_on;
  State_codec.put_int w t.blink_count;
  State_codec.put_bool w t.phase.odd_field

let write_waiting w t =
  State_codec.put_int w (List.length t.waiting);
  List.iter (fun (r, bits) -> State_codec.put_int w r; State_codec.put_int w bits) t.waiting

let write_frame w t =
  State_codec.put_int w t.line;
  State_codec.put_int w t.frame_line;
  State_codec.put_bool w t.in_display;
  State_codec.put_int w t.phase.down;
  State_codec.put_bool w (Option.is_some t.counter_reset);
  Option.iter (State_codec.put_int w) t.counter_reset

let write_sprites w t =
  State_codec.put_bool w t.fifth_told;
  State_codec.put_bool w t.collision_told;
  State_codec.put_int w t.collision_x;
  State_codec.put_int w t.collision_y

let write_search_state w t =
  State_codec.put_bool w t.cmd_bd;
  State_codec.put_int w t.cmd_asx

let write_access w access =
  let put code held = List.iter (State_codec.put_int w) (code :: held) in
  match access with
  | Point_read -> put 0 []
  | Pset_read -> put 1 []
  | Pset_write under -> put 2 [ under ]
  | Srch_read -> put 3 []
  | Line_read -> put 4 []
  | Line_write under -> put 5 [ under ]
  | Hmmv_write -> put 6 []
  | Hmmm_read -> put 7 []
  | Hmmm_write byte -> put 8 [ byte ]
  | Ymmm_read -> put 9 []
  | Ymmm_write byte -> put 10 [ byte ]
  | Lmmv_read -> put 11 []
  | Lmmv_write under -> put 12 [ under ]
  | Lmmm_source -> put 13 []
  | Lmmm_read source -> put 14 [ source ]
  | Lmmm_write { source; under } -> put 15 [ source; under ]

let read_access r =
  let byte () = State_codec.get_int r ~min:0 ~max:255 in
  match State_codec.get_int r ~min:0 ~max:15 with
  | 0 -> Point_read
  | 1 -> Pset_read
  | 2 -> Pset_write (byte ())
  | 3 -> Srch_read
  | 4 -> Line_read
  | 5 -> Line_write (byte ())
  | 6 -> Hmmv_write
  | 7 -> Hmmm_read
  | 8 -> Hmmm_write (byte ())
  | 9 -> Ymmm_read
  | 10 -> Ymmm_write (byte ())
  | 11 -> Lmmv_read
  | 12 -> Lmmv_write (byte ())
  | 13 -> Lmmm_source
  | 14 -> Lmmm_read (byte ())
  | 15 ->
    let source = byte () in
    Lmmm_write { source; under = byte () }
  | _ -> State_codec.fail "invalid VDP command access"

let write_engine w t =
  State_codec.put_bool w (Option.is_some t.engine);
  Option.iter
    (fun e ->
      write_access w e.next;
      List.iter (State_codec.put_int w) [ e.at; e.x; e.units; List.length e.cpu_slots ];
      List.iter (State_codec.put_int w) e.cpu_slots)
    t.engine

(* States without [write_frame]'s section have a line that counts from display
   line 0 to the end of a frame of 262 or 313 lines. The picture came [down]
   lines below its usual place, and the next one comes [next_down] lines below it
   if the counter's reset has been. *)
let place_from_display t ~line ~down ~next_down =
  let started = line - (frame_lines t - usual_place t - down) in
  t.phase <- { t.phase with down };
  t.line <- line;
  t.counter_reset <- None;
  t.frame_line <- (if started < 0 then started + frame_lines t else started);
  if started >= 0 then begin
    let next = Option.value next_down ~default:(adjust_down t) in
    if next_down = None then place_counter_reset t;
    if t.counter_reset = None then t.line <- started - usual_place t - next
  end;
  let now = (t.line, t.cycle_in_line) in
  t.in_display <- now >= (-1, slots_cycle) && now < (visible_lines t, slots_cycle)

let read_state r t =
  State_codec.fill_int_array r ~min:0 ~max:255 t.regs;
  let vram = State_codec.get_bytes r in
  if Bytes.length vram <> Bytes.length t.vram then State_codec.fail "invalid VRAM size";
  Bytes.blit vram 0 t.vram 0 (Bytes.length vram);
  State_codec.fill_int_array r ~min:0 ~max:0x777 t.palette;
  (* As if R#13 had just been written, unless the state holds [read_blink]'s
     section too. *)
  restart_blink t;
  t.waiting <- [];
  let palette_byte =
    if State_codec.get_bool r then Some (State_codec.get_int r ~min:0 ~max:255) else None
  in
  t.pal_first <- Option.is_none palette_byte;
  t.addr <- State_codec.get_int r ~min:(0) ~max:16383;
  t.data_latch <- State_codec.get_int r ~min:(0) ~max:255;
  t.read_buf <- State_codec.get_int r ~min:(0) ~max:255;
  t.pal_idx <- State_codec.get_int r ~min:(0) ~max:15;
  t.status0 <- State_codec.get_int r ~min:(0) ~max:255;
  t.status1 <- State_codec.get_int r ~min:(0) ~max:255;
  let saved_line = State_codec.get_int r ~min:0 ~max:(ntsc_lines + pal_lines - 1) in
  t.pal <- saved_line >= ntsc_lines;
  t.cycle_in_line <- State_codec.get_int r ~min:(0) ~max:227;
  (* As if R#18 had not changed since the picture got its place. *)
  place_from_display t ~down:(adjust_down t) ~next_down:None
    ~line:(if t.pal then saved_line - ntsc_lines else saved_line);
  fill_all_lines t;
  t.tx_dx <- State_codec.get_int r ~min:(0) ~max:511;
  (* ARG and mode can change during a transfer: permit every coordinate
     reachable across 512 units at up to four pixels per byte. *)
  t.tx_adx <- State_codec.get_int r ~min:(-2048) ~max:2559;
  t.tx_anx <- State_codec.get_int r ~min:(0) ~max:512;
  t.tx_nx <- State_codec.get_int r ~min:(0) ~max:512;
  t.tx_dy <- State_codec.get_int r ~min:(-1024) ~max:2047;
  t.tx_ny <- State_codec.get_int r ~min:(0) ~max:1024;
  t.write_mode <- State_codec.get_bool r;
  t.latch_first <- State_codec.get_bool r;
  (* The builds whose ports had a latch each kept the palette's byte apart. It is
     the one still wanted, unless port 0x99 waits for its second byte too. *)
  (match palette_byte with
   | Some byte when t.latch_first -> t.data_latch <- byte
   | Some _ | None -> ());
  ignore (State_codec.get_bool r);
  (* CE follows from the transfer below and the engine's own section. *)
  ignore (State_codec.get_bool r);
  t.tx_active <- State_codec.get_bool r;
  t.tx_hm <- State_codec.get_bool r;
  t.cmd_tr <- State_codec.get_bool r;
  t.tx_pending <- State_codec.get_bool r;
  t.cmd_bd <- false;
  t.cmd_asx <- 0;
  if t.tx_active && (t.tx_nx = 0 || t.tx_anx = 0 || t.tx_anx > t.tx_nx || t.tx_ny = 0) then
    State_codec.fail "invalid active VDP transfer"

let read_blink r t =
  let blink_on = State_codec.get_bool r in
  t.blink_count <- State_codec.get_int r ~min:0 ~max:(10 * 15);
  t.phase <- { t.phase with blink_on; odd_field = State_codec.get_bool r };
  fill_all_lines t

let read_waiting r t =
  let entry _ =
    let register = State_codec.get_int r ~min:0 ~max:(reg_count - 1) in
    let bits = State_codec.get_int r ~min:0 ~max:255 in
    if bits land lnot (bits_at_line_start register) <> 0 then
      State_codec.fail "invalid waiting VDP register";
    (register, bits)
  in
  t.waiting <- List.init (State_codec.get_int r ~min:0 ~max:4) entry

(* The section of the builds that kept every picture 262 or 313 lines from the
   last. [read_state] has placed the frame by R#18; this takes that back. *)
let read_adjust r t =
  let get_down () = State_codec.get_int r ~min:(-7) ~max:8 in
  let down = get_down () in
  let next_down = if State_codec.get_bool r then Some (get_down ()) else None in
  place_from_display t ~down ~next_down
    ~line:(if t.line < 0 then t.line + frame_lines t else t.line);
  fill_all_lines t

(* The counter resets on lines 8 to 23 of a frame, 17 to 54 lines above the
   picture, and a frame has 262 or 313 lines. *)
let read_frame r t =
  t.line <- State_codec.get_int r ~min:(-54) ~max:(pal_lines - 1);
  t.frame_line <- State_codec.get_int r ~min:0 ~max:(frame_lines t - 1);
  t.in_display <- State_codec.get_bool r;
  t.phase <- { t.phase with down = State_codec.get_int r ~min:(-pal_lines) ~max:pal_lines };
  t.counter_reset <-
    (if State_codec.get_bool r then Some (State_codec.get_int r ~min:0 ~max:23) else None);
  fill_all_lines t

let read_sprites r t =
  t.fifth_told <- State_codec.get_bool r;
  t.collision_told <- State_codec.get_bool r;
  t.collision_x <- State_codec.get_int r ~min:0 ~max:(255 + collision_x_offset);
  t.collision_y <-
    State_codec.get_int r ~min:(-54 + collision_y_offset) ~max:(pal_lines + collision_y_offset)

let read_search_state r t =
  t.cmd_bd <- State_codec.get_bool r;
  set_asx t (State_codec.get_int r ~min:(-1024) ~max:2047)

let read_engine r t =
  if State_codec.get_bool r then begin
    if t.tx_active then State_codec.fail "a VDP command beside a transfer";
    (* Two lines are more than the longest wait and the CPU's slots after it. *)
    let tick () = State_codec.get_int r ~min:(now_tick t) ~max:(2 * Vdp_slots.ticks_per_line) in
    let counter () = State_codec.get_int r ~min:0 ~max:1023 in
    let next = read_access r in
    let at = tick () in
    let x = counter () in
    let units = counter () in
    let taken = State_codec.get_int r ~min:0 ~max:(State_codec.remaining r / 8) in
    let cpu_slots = List.init taken (fun _ -> tick ()) in
    t.engine <- Some { next; at; x; units; cpu_slots }
  end

(* Builds that saved a command's time had written its whole result when it
   started, so what is left of it is nothing. *)
let read_finished_command r (_ : t) =
  for _ = 1 to 3 do ignore (State_codec.get_int r ~min:0 ~max:max_int) done

(* What a display line of the picture was drawn with, but the VRAM of the line
   drawn last: an observer wants one list, not one for every line. *)
let shown_lines t =
  let _, h = frame_dims t in
  let until = Seq.fold_left (fun last y -> max last (next_write t y)) 0 (Seq.init h Fun.id) in
  let vram = Bytes.copy t.vram in
  Vram_history.take_back t.written_over vram ~from:(Vram_history.written t.written_over) ~until;
  (h, fun y -> { (line_view t y) with vram })

let name_columns t =
  match display_mode t with
  | Text1 -> 40
  | Text2 -> 80
  | Multicolor | Graphic1 | Graphic2 | Graphic3 -> 32
  | Graphic4 | Graphic5 | Graphic6 | Graphic7 | Undefined _ -> 0

type row = { mode : display_mode; names : string }

(* The names on display line [y]. R#23 moves the rows of the tile modes, and only
   the dots inside a row of text. *)
let name_row t y =
  let row = if mode_text t then y / 8 else ((y + t.regs.(23)) land 255) / 8 in
  let columns = name_columns t and first = first_name t in
  { mode = display_mode t;
    names =
      String.init columns (fun column ->
          Char.chr (name_at t ~first ((row * columns) + column))) }

let sprites_on t =
  sprite_mode t <> None && t.regs.(8) land 0x02 = 0 && not (blanked t)

type sprite = { index : int; x : int; y : int; pattern : int; colour : int }

let listed_sprites t =
  match sprite_mode t with
  | None -> []
  | Some mode ->
    let e = sprite_env t mode in
    List.map
      (fun index ->
        { index;
          y = Sprites.attribute e index 0;
          x = Sprites.attribute e index 1;
          pattern = Sprites.attribute e index 2;
          colour = Sprites.colour_byte e index 0 })
      (Sprites.entries e)

type shown = { rows : row list; sprites : sprite list }

let shown t =
  let h, line = shown_lines t in
  { rows = List.init ((h + 7) / 8) (fun row -> name_row (line (row * 8)) (row * 8));
    sprites =
      (match Seq.find sprites_on (Seq.map line (Seq.init h Fun.id)) with
       | Some with_sprites -> listed_sprites with_sprites
       | None -> []) }

let shown_text t =
  let letter = function '\000' -> ' ' | ' ' .. '~' as c -> c | _ -> '.' in
  let { rows; _ } = shown t in
  if List.for_all (fun row -> row.names = "") rows then ""
  else String.concat "" (List.map (fun row -> String.map letter row.names ^ "\n") rows)
