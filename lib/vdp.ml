(* V9938 의 TMS9918 호환 표면. 모드 비트: M3 = R0 bit1, M2 = R1 bit3,
   M1 = R1 bit4 (텍스트). 테이블 베이스:
   TEXT   NT=R2<<10, PT=R4<<8,  색 = R7 (FG<<4|BG)
   G1     NT=R2<<10, PT=R4<<11, CT=R3<<6 (타일/8 바이트)
   G2     NT=R2<<10, PT=R4<<11, CT=R3<<6 — 어드레싱에 0x800/0x40 미러
   팔레트 쓰기: 0x9A 인덱스, 0x9B 두 번 — 첫 (R<<4|B), 둘째 (G<<4).
   VBlank: 라인 192 진입에서 status0 bit7 과 INT. IE = R1 bit5. *)

(* 시간이 걸리는 블록 명령. 단위는 HMMV·HMMM·YMMM 이 VRAM 바이트, LMMV·LMMM 이
   점, LINE 이 긴 변의 한 걸음이다. POINT·PSET·SRCH 는 폴링 한 번 안에 끝나서
   여기에 없다. *)
type timed = Hmmv | Lmmv | Hmmm | Lmmm | Ymmm | Line

let timed_code = function
  | Hmmv -> 0 | Lmmv -> 1 | Hmmm -> 2 | Lmmm -> 3 | Ymmm -> 4 | Line -> 5

let timed_of_code = function
  | 0 -> Hmmv | 1 -> Lmmv | 2 -> Hmmm | 3 -> Lmmm | 4 -> Ymmm | 5 -> Line
  | _ -> State_codec.fail "invalid VDP command kind"

type t = {
  regs : int array;
  vram : Bytes.t;
  mutable addr : int;
  mutable write_mode : bool;
  mutable latch_first : bool;
  mutable latch_lo : int;
  mutable read_buf : int;
  mutable pal_idx : int;
  mutable pal_first : int option;
  palette : int array;
  mutable status0 : int;
  mutable status1 : int;
  mutable line : int;
  mutable cycle_in_line : int;
  mutable pal : bool;
  (* 표시 줄마다 그 줄의 표시가 시작될 때의 레지스터와 팔레트. 화면은 프레임
     끝의 값이 아니라 줄마다 이 값으로 그린다 (openMSX 는 레지스터 쓰기 시각
     까지의 픽셀을 옛 값으로 그린다). 줄 y 의 값은 line_regs.(y * reg_count ..)
     와 line_pal.(y * 16 ..) 에 있고, 한 번도 잡히지 않은 줄은 line_seen.(y) =
     false 라 지금 값을 쓴다. 저장 상태에 넣지 않는다: 복원하면 지금 값으로
     채운다. *)
  line_regs : int array;
  line_pal : int array;
  line_seen : bool array;
  mutable int_pending : bool;
  mutable cmd_ce : bool;
  (* 블록 명령은 시작할 때 결과를 VRAM 에 한꺼번에 쓰고, CE 만 걸리는 시간만큼
     선 채로 남는다. [cmd_wait] 는 엔진이 일을 시작하기까지 남은 VDP 틱,
     [cmd_left] 는 남은 단위 수의 [unit_scale] 배. [cmd_left] > 0 이면 CE 가 서 있다. *)
  mutable cmd_kind : timed;
  mutable cmd_wait : int;
  mutable cmd_left : int;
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
     S#8/S#9 가 돌려주는 마지막 SRCH 의 X(openMSX 의 ASX). *)
  mutable cmd_bd : bool;
  mutable srch_x : int;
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

let create () =
  let pal = Array.make 16 0 in
  Array.iteri (fun i v -> pal.(i) <- v) default_palette;
  {
    regs = Array.make reg_count 0;
    vram = Bytes.make 0x20000 '\000';
    addr = 0;
    write_mode = false;
    latch_first = true;
    latch_lo = 0;
    read_buf = 0;
    pal_idx = 0;
    pal_first = None;
    palette = pal;
    status0 = 0;
    status1 = 0;
    line = 0;
    cycle_in_line = 0;
    pal = false;
    line_regs = Array.make (max_snap_lines * reg_count) 0;
    line_pal = Array.make (max_snap_lines * 16) 0;
    line_seen = Array.make max_snap_lines false;
    int_pending = false;
    cmd_ce = false;
    cmd_kind = Hmmv;
    cmd_wait = 0;
    cmd_left = 0;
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
    srch_x = 0;
    tx_pending = false;
    wlog = Array.make 65536 (0, 0, 0);
    wlog_i = 0;
    cmd_log = [];
  }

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

(* S#2 HR (bit 5) and VR (bit 6), after openMSX VDP.cc peekStatusReg case 2.
   A line runs from one right border to the next in this model, so HR is the
   first stretch of every line: openMSX getHR is 1 for HBLANK_LEN_GFX = 312
   ticks after the right border, HBLANK_LEN_TXT = 404 in the text modes
   (DisplayMode::isTextMode: TEXT1, TEXT2 and TEXT1Q, code 0x05, which
   [display_mode] leaves Undefined). One Z80 cycle is 6 VDP ticks, so that is
   52 and 67.3 cycles.

   VR is 1 from the display end to one line before the next display start:
   openMSX [ticksThisFrame < displayStart - TICKS_PER_LINE || ticksThisFrame
   >= displayEnd]. Here it rises with S#0 F at the end of the last display
   line and drops 48 cycles into the last line of the frame (1368 - 1282 +
   202 = 288 ticks). openMSX raises it 48 cycles later than this model's F
   (issue #63). *)
let hr_cycles_graphic = 52
let hr_cycles_text = 68
let vr_fall_cycle = 48

let text_timing t =
  match display_mode t with
  | Text1 | Text2 | Undefined 0x05 -> true
  | Multicolor | Graphic1 | Graphic2 | Graphic3 | Graphic4 | Graphic5
  | Graphic6 | Graphic7 | Undefined _ -> false

let horizontal_retrace t =
  t.cycle_in_line < (if text_timing t then hr_cycles_text else hr_cycles_graphic)

let vertical_retrace t =
  t.line >= visible_lines t
  && not (t.line = frame_lines t - 1 && t.cycle_in_line >= vr_fall_cycle)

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

let swap_cells t i j =
  let c = Bytes.get t.vram i in
  Bytes.set t.vram i (Bytes.get t.vram j);
  Bytes.set t.vram j c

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
  if a < 0x20000 then Bytes.set t.vram a (Char.chr (v land 0xff))

let logical op a c =
  if op land 8 <> 0 && c = 0 then a
  else match op land 7 with
  | 0 -> c
  | 1 -> a land c
  | 2 -> a lor c
  | 3 -> a lxor c
  | 4 -> lnot c
  | _ -> a

let pixel_shift t x =
  let ppb = pixels_per_byte t in
  (ppb - 1 - (x land (ppb - 1))) * (8 / ppb)
let pixel_mask t = (1 lsl (8 / pixels_per_byte t)) - 1
let point t extended x y =
  (read_vram t (vram_addr t extended x y) lsr pixel_shift t x) land pixel_mask t
let pset t extended x y op color =
  let a = vram_addr t extended x y in
  let old = read_vram t a and mask = pixel_mask t and shift = pixel_shift t x in
  let color = logical op ((old lsr shift) land mask) (color land mask) land mask in
  write_vram t a ((old land (lnot (mask lsl shift))) lor (color lsl shift))

let clip_x t ~byte ~reverse ~x ~nx =
  let unit_size = if byte then pixels_per_byte t else 1 in
  let width = (bitmap_layout t).width / unit_size in
  let x = x / unit_size and n = nx / unit_size in
  if x >= width then 1
  else min (if n = 0 then width else n) (if reverse then x + 1 else width - x)
let clip_y ~reverse ~y ~ny =
  let n = if ny = 0 then 1024 else ny in
  if reverse then min n (y + 1) else n

(* SRCH: (SX, SY) 에서 한 줄을 훑어 R#44 의 색과 같은 점(EQ=0) 또는 다른 점
   (EQ=1)을 찾는다. 찾으면 BD 를 세운다. 줄 끝(X 가 폭을 넘거나 음수)에서
   멈추면 BD 는 그대로다. 멈춘 X 는 S#8/S#9 로 읽힌다(openMSX
   VDPCmdEngine::executeSrch). *)
let srch t ~mxs ~arg ~sx ~sy =
  let cl = t.regs.(44) land pixel_mask t in
  let tx = if arg land 4 <> 0 then -1 else 1 in
  let want_different = arg land 2 <> 0 in
  let width = (bitmap_layout t).width in
  let rec scan x =
    if (point t mxs x sy = cl) <> want_different then begin
      t.cmd_bd <- true;
      x
    end else
      let x = x + tx in
      if x land width <> 0 then x else scan x
  in
  t.srch_x <- scan sx

(* SY·DY·NY 는 10비트다. 명령이 줄을 마칠 때마다 레지스터가 갱신되어, 다음
   명령이 DY·NY 를 다시 쓰지 않으면 그 값에서 시작한다
   (openMSX VDPCmdEngine::executeLmmv 등의 `DY += TY; --NY`). SX·DX·NX 는
   명령이 바꾸지 않는다. *)
let set_reg_y t lo hi v =
  t.regs.(lo) <- v land 0xff;
  t.regs.(hi) <- (t.regs.(hi) land lnot 3) lor ((v lsr 8) land 3)

(* LINE: NX 는 긴 변, NY 는 짧은 변이고 MAJ(ARG bit0)가 긴 변의 축(0 = X)이다.
   브레젠험 오차 ASX 로 긴 변을 한 칸씩 가며 NX + 1 개를 찍는다
   (openMSX VDPCmdEngine::executeLine, 실기로 확인한 종료 판정 순서).
   끝난 줄의 DY 를 돌려준다 — 짧은 변으로 한 칸 갈 때마다 DY 가 레지스터에서
   바뀌므로 다음 명령이 그 값에서 시작한다. *)
let line t ~mxd ~arg ~op ~dx ~dy =
  let cl = t.regs.(44) land pixel_mask t in
  let width = (bitmap_layout t).width in
  let nx = reg16 t 40 41 and ny = reg_y t 42 43 in
  let tx = if arg land 4 <> 0 then -1 else 1
  and ty = if arg land 8 <> 0 then -1 else 1 in
  let major_y = arg land 1 <> 0 in
  (* ASX 는 32비트 부호 없는 값이라 NX = 0 이면 (0 - 1) 이 0xFFFFFFFF 가 된다. *)
  let rec draw ~adx ~dy ~asx ~anx =
    pset t mxd adx dy op cl;
    let finished = anx = nx in
    if not major_y then begin
      let adx = adx + tx in
      if finished || adx land width <> 0 then dy
      else begin
        let asx, dy, stop =
          if asx < ny then (asx + nx, dy + ty, ty < 0 && dy + ty < 0)
          else (asx, dy, false) in
        if stop then dy
        else draw ~adx ~dy ~asx:((asx - ny) land 1023) ~anx:(anx + 1)
      end
    end else begin
      let dy = dy + ty in
      if ty < 0 && dy < 0 then dy
      else begin
        let asx, adx = if asx < ny then (asx + nx, adx + tx) else (asx, adx) in
        let asx = (asx - ny) land 1023 in
        if finished || adx land width <> 0 then dy
        else draw ~adx ~dy ~asx ~anx:(anx + 1)
      end
    end
  in
  draw ~adx:dx ~dy ~asx:(((nx - 1) land 0xffffffff) lsr 1) ~anx:0

(* 블록 명령 실행 — 결과를 한꺼번에 VRAM 에 쓰고, 걸리는 시간은 반환한 단위
   수로 [start_command] 가 CE 에 반영한다(POINT·PSET·SRCH 는 0). 줄을 마칠 때마다 DY·NY
   (복사 명령은 SY 도)를 레지스터에 되써서, 다음 명령이 그 값에서 시작한다.
   CPU 동기 전송 LMMC/HMMC 는 R#44 쓰기가 구동하는 transfer_byte 로, LMCM 은
   S#7 읽기가 구동하는 lmcm_fetch 로 처리한다. *)
let exec_command t =
  let cmd = t.regs.(46) lsr 4 and op = t.regs.(46) land 15 in
  let line_steps = reg16 t 40 41 in
  let arg = t.regs.(45) in
  let reverse_x = arg land 4 <> 0 and reverse_y = arg land 8 <> 0 in
  let mxs = arg land 0x10 <> 0 and mxd = arg land 0x20 <> 0 in
  let sx = reg16 t 32 33 and sy = reg_y t 34 35 in
  let dx = reg16 t 36 37 and dy = reg_y t 38 39 in
  let byte = cmd >= 0xc in
  let nx = if cmd = 0xe then 512 else reg16 t 40 41 in
  let ny = reg_y t 42 43 in
  let ny_start = ny in
  let src_x = if cmd = 0xe then dx else sx in
  let copy = cmd = 9 || cmd = 0xd || cmd = 0xe in
  let nx =
    let dest = clip_x t ~byte ~reverse:reverse_x ~x:dx ~nx in
    if copy then min dest (clip_x t ~byte ~reverse:reverse_x ~x:src_x ~nx)
    else dest in
  let ny =
    let dest = clip_y ~reverse:reverse_y ~y:dy ~ny in
    if copy then min dest (clip_y ~reverse:reverse_y ~y:sy ~ny) else dest in
  let step_x n = (if reverse_x then -n else n) * (if byte then pixels_per_byte t else 1) in
  let step_y n = if reverse_y then -n else n in
  if cmd = 4 then (t.regs.(44) <- point t mxs sx sy; 0)
  else if cmd = 5 then (pset t mxd dx dy op t.regs.(44); 0)
  else if cmd = 6 then (srch t ~mxs ~arg ~sx ~sy; 0)
  else if cmd = 7 then (set_reg_y t 38 39 (line t ~mxd ~arg ~op ~dx ~dy); line_steps)
  else if cmd = 8 || cmd = 9 || cmd = 0xc || cmd = 0xd || cmd = 0xe then begin
    for row = 0 to ny - 1 do
      for col = 0 to nx - 1 do
        let x = dx + step_x col and y = dy + step_y row in
        if byte then begin
          let value = if copy then
              read_vram t (vram_addr t (if cmd = 0xe then mxd else mxs)
                (src_x + step_x col) (sy + step_y row))
            else t.regs.(44) in
          write_vram t (vram_addr t mxd x y) value
        end else begin
          let value = if copy then point t mxs (sx + step_x col) (sy + step_y row)
            else t.regs.(44) in
          pset t mxd x y op value
        end
      done;
      let done_rows = row + 1 in
      set_reg_y t 38 39 (dy + step_y done_rows);
      set_reg_y t 42 43 (ny_start - done_rows);
      if copy then set_reg_y t 34 35 (sy + step_y done_rows)
    done;
    nx * ny
  end
  else 0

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
    set_reg_y t 38 39 t.tx_dy;
    set_reg_y t 42 43 (reg_y t 42 43 - 1);
    t.tx_adx <- t.tx_dx;
    t.tx_anx <- t.tx_nx;
    t.tx_ny <- t.tx_ny - 1;
    if t.tx_ny = 0 then begin
      t.tx_active <- false;
      t.cmd_ce <- false
      (* TR 은 다음 S#2 읽기에서 해제된다 — openMSX commandDone. *)
    end
  end

(* LMCM: VRAM 의 점을 CPU 가 S#7 로 읽는다. 시작할 때 첫 점이 R#44(COL)에
   들어오고, S#7 을 읽을 때마다 다음 점이 들어온다. 마지막 점이 COL 에
   들어오는 순간 CE 가 내려가고 TR 은 그 점을 읽을 때까지 남는다
   (openMSX startLmcm·executeLmcm·resetColor). tx_adx = ASX, tx_dx = SX,
   tx_dy = SY, tx_anx = 이 줄에 남은 점, tx_ny = 남은 줄. SY·NY 는 줄을 마칠
   때마다 레지스터에 되쓴다. *)
let lmcm_fetch t =
  let arg = t.regs.(45) in
  let mxs = arg land 0x10 <> 0 in
  t.regs.(44) <- point t mxs t.tx_adx t.tx_dy;
  t.tx_adx <- t.tx_adx + (if arg land 4 <> 0 then -1 else 1);
  t.tx_anx <- t.tx_anx - 1;
  if t.tx_anx = 0 then begin
    t.tx_dy <- t.tx_dy + (if arg land 8 <> 0 then -1 else 1);
    set_reg_y t 34 35 t.tx_dy;
    set_reg_y t 42 43 (reg_y t 42 43 - 1);
    t.tx_adx <- t.tx_dx;
    t.tx_anx <- t.tx_nx;
    t.tx_ny <- t.tx_ny - 1;
    if t.tx_ny = 0 then begin
      t.tx_active <- false;
      t.cmd_ce <- false
    end
  end

let lmcm_active t = t.tx_active && t.regs.(46) lsr 4 = 0xa

(* 블록 명령이 걸리는 시간.

   명령 엔진은 VRAM 슬롯이 비는 틈에만 접근해서, 같은 명령도 표시가 켜진
   활성 줄(스프라이트가 켜지면 더 느리게)에서는 표시가 꺼졌거나 VBlank 인
   줄보다 느리다. 값은 openMSX(my8250cbios, V9938)에서 같은 명령을 NX·NY 를
   바꿔 가며 돌려 CE 가 서 있던 시간을 잰 기울기다. 단위당 VDP 틱(21.477 MHz)
   의 10배이고, SCREEN 5·7(G4·G7)에서 잰 값이 1% 안에서 같아 모드별로 가르지
   않는다. 틱 하나는 Z80 사이클의 1/6 이다. *)
type engine_state = Blank | Display | Sprites

let unit_cost10 kind state =
  match kind, state with
  | Hmmv, Blank -> 499 | Hmmv, Display -> 629 | Hmmv, Sprites -> 651
  | Lmmv, Blank -> 981 | Lmmv, Display -> 1241 | Lmmv, Sprites -> 1387
  | Hmmm, Blank -> 920 | Hmmm, Display -> 980 | Hmmm, Sprites -> 1342
  | Lmmm, Blank -> 1303 | Lmmm, Display -> 1329 | Lmmm, Sprites -> 1529
  | Ymmm, Blank -> 652 | Ymmm, Display -> 910 | Ymmm, Sprites -> 1220
  | Line, Blank -> 1304 | Line, Display -> 1400 | Line, Sprites -> 1592

(* 남은 단위 수를 정수로 세는 배율. 명령어 하나(4~23 사이클 = 24~138 틱)가 지나는
   동안 한 일을 나눗셈으로 내려 버릴 때 잃는 몫이 1 단위의 100만분의 1 안이다. *)
let unit_scale = 1_000_000

(* 가장 긴 명령: 한 줄 512점(NX = 0)이 1024줄(NY = 0) *)
let max_units = 512 * 1024

(* 명령을 발행한 뒤 엔진이 첫 단위를 시작하기까지 걸리는 VDP 틱. *)
let command_start_ticks = 400
let ticks_per_cycle = 6

let engine_state t ~line =
  if t.regs.(1) land 0x40 = 0 || line >= visible_lines t then Blank
  else if t.regs.(8) land 0x02 = 0 then Sprites
  else Display

(* [cycles] Z80 사이클 동안 명령 엔진을 진행한다. 줄이 바뀔 때마다 그 줄의
   상태로 비용을 다시 고른다. 호출은 [t.line]·[t.cycle_in_line] 을 옮기기 전이다. *)
let advance_command t ~cycles =
  if t.cmd_left > 0 then begin
    let line = ref t.line and col = ref t.cycle_in_line and todo = ref cycles in
    while !todo > 0 && t.cmd_left > 0 do
      let seg = min !todo (cycles_per_line - !col) in
      let ticks = seg * ticks_per_cycle in
      let waited = min t.cmd_wait ticks in
      t.cmd_wait <- t.cmd_wait - waited;
      let busy = ticks - waited in
      if busy > 0 then begin
        let cost = unit_cost10 t.cmd_kind (engine_state t ~line:!line) in
        t.cmd_left <- max 0 (t.cmd_left - (busy * 10 * unit_scale / cost))
      end;
      todo := !todo - seg;
      col := !col + seg;
      if !col >= cycles_per_line then begin
        col := 0;
        line := if !line + 1 >= frame_lines t then 0 else !line + 1
      end
    done;
    if t.cmd_left = 0 then t.cmd_ce <- false
  end

let start_command t =
  let cmr_v = t.regs.(46) in
  t.cmd_log <- (cmr_v, reg16 t 36 37, reg16 t 38 39, reg16 t 42 43) :: List.filteri (fun i _ -> i < 31) t.cmd_log;
  let cmd = t.regs.(46) lsr 4 in
  t.cmd_wait <- 0;
  t.cmd_left <- 0;
  if cmd = 0xA then begin
    let reverse_x = t.regs.(45) land 4 <> 0 in
    t.tx_active <- true;
    t.tx_hm <- false;
    t.tx_dx <- reg16 t 32 33;
    t.tx_adx <- t.tx_dx;
    t.tx_nx <- clip_x t ~byte:false ~reverse:reverse_x ~x:t.tx_dx ~nx:(reg16 t 40 41);
    t.tx_anx <- t.tx_nx;
    t.tx_dy <- reg_y t 34 35;
    t.tx_ny <- clip_y ~reverse:(t.regs.(45) land 8 <> 0) ~y:t.tx_dy ~ny:(reg_y t 42 43);
    t.cmd_ce <- true;
    t.cmd_tr <- true;
    lmcm_fetch t
  end
  else if cmd = 0xB || cmd = 0xF then begin
    t.tx_active <- true;
    t.tx_hm <- cmd = 0xF;
    t.tx_dx <- reg16 t 36 37;
    t.tx_adx <- t.tx_dx;
    (* openMSX clipNX_1_byte / clipNX_1_pixel: 한 줄 폭을 넘는 NX 는
       잘린다 — HMMC 는 바이트 단위, LMMC 는 픽셀 단위. *)
    t.tx_nx <- clip_x t ~byte:t.tx_hm ~reverse:(t.regs.(45) land 4 <> 0)
        ~x:t.tx_dx ~nx:(reg16 t 40 41);
    t.tx_anx <- t.tx_nx;
    t.tx_dy <- reg_y t 38 39;
    t.tx_ny <- clip_y ~reverse:(t.regs.(45) land 8 <> 0)
        ~y:t.tx_dy ~ny:(reg_y t 42 43);
    t.cmd_ce <- true;
    t.cmd_tr <- true;
    (* 발행 전 R#44 에 쓰인 첫 픽셀이 큐에 있으면 즉시 소비. *)
    if t.tx_pending then begin
      t.tx_pending <- false;
      transfer_byte t t.regs.(44)
    end
  end
  else begin
    t.tx_active <- false;
    t.cmd_tr <- false;
    let units = exec_command t in
    let kind =
      match cmd with
      | 7 -> Some Line | 8 -> Some Lmmv | 9 -> Some Lmmm
      | 0xc -> Some Hmmv | 0xd -> Some Hmmm | 0xe -> Some Ymmm
      | _ -> None in
    match kind with
    | Some kind when units > 0 ->
      t.cmd_kind <- kind;
      t.cmd_wait <- command_start_ticks;
      t.cmd_left <- units * unit_scale;
      t.cmd_ce <- true
    | Some _ | None -> t.cmd_ce <- false
  end

let write_reg t r v =
  let old = t.regs.(r) in
  t.regs.(r) <- v land 0xff;
  if r = 8 && (old lxor v) land vr_bit <> 0 then rewire_vram t ~vr:(v land vr_bit <> 0);
  if r = 44 then begin
    if lmcm_active t then ()
    else if t.tx_active then transfer_byte t v else t.tx_pending <- true
  end
  else if r = 46 then start_command t
  else if r = 16 then begin
    (* R#16 이 팔레트 인덱스를 다시 고르면 진행 중이던 첫 바이트는 버린다.
       흘러들면 다음 색의 채널이 한 칸 어긋난다. *)
    t.pal_first <- None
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
  t.read_buf <- read_vram t (cpu_addr t);
  increment_addr t

(* Port 0x99 takes two bytes, and the VDP drops a first byte left waiting
   when the CPU writes port 0x98 or reads port 0x98 or 0x99 (openMSX
   VDP::writeIO case 0 and VDP::readIO clear registerDataStored). The next
   0x99 byte is then a first byte again. *)
let io_write t ~port v =
  log_w t (port land 0xff) t.addr v;
  match port with
  | 0x98 ->
    write_vram t (cpu_addr t) v;
    t.read_buf <- v land 0xff;
    increment_addr t;
    t.latch_first <- true
  | 0x99 ->
    if t.latch_first then begin
      t.latch_lo <- v land 0xff;
      t.latch_first <- false
    end else begin
      let b2 = v land 0xff in
      if b2 land 0x80 <> 0 then begin
        (* 레지스터 쓰기: 첫 바이트가 값, 둘째가 0x80|번호. bit 6 도 서
           있으면(0xC0-0xFF) 레지스터 쓰기가 아니다 — openMSX VDP::writeIO
           는 V9938 에서 이 경우를 아무것도 하지 않는다(SNOW26 데모). *)
        if b2 land 0x40 = 0 then set_reg t (b2 land 0x3f) (t.latch_lo land 0xff)
      end else begin
        t.addr <- ((b2 land 0x3f) lsl 8) lor t.latch_lo;
        t.write_mode <- b2 land 0x40 <> 0;
        if not t.write_mode then prefetch t
      end;
      t.latch_first <- true
    end
  | 0x9A ->
    (* V9938 palette bytes: 0RRR0BBB, then 00000GGG. *)
    (match t.pal_first with
     | None -> t.pal_first <- Some (v land 0xff)
     | Some lo ->
       let r = (lo lsr 4) land 7 and b = lo land 7 in
       let g = v land 7 in
       let idx = t.regs.(16) land 0x0f in
       t.palette.(idx) <- (g lsl 8) lor (r lsl 4) lor b;
       t.regs.(16) <- (idx + 1) land 0x0f;
       t.pal_first <- None)
  | 0x9B ->
    (* 간접 레지스터 쓰기: R#17 이 포인터, bit7=1 이면 증가 금지. *)
    let p = t.regs.(17) in
    set_reg t (p land 0x3f) v;
    if p land 0x80 = 0 then t.regs.(17) <- (p + 1) land 0x3f
  | _ -> ()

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
        let x = t.status0 in
        t.status0 <- 0;
        t.int_pending <- false;
        x
      | 1 ->
        let x = t.status1 in
        t.status1 <- 0;
        x
      | 2 ->
        (* TR: 전송 가능. CPU 동기 전송은 엔진 속도를 모델하지 않아 전송 중엔
           언제나 받을 수 있다 — 읽어도 유지. 완료 직후에는 한 번 1을 보여주고
           해제한다 (openMSX commandDone: "TR is reset when S#2 is
           read next") — 완료 감지는 그다음 읽기부터 TR=0 && CE=0. *)
        let v =
          ((if t.cmd_ce then 1 else 0)
           lor (if t.cmd_tr || t.tx_active then 0x80 else 0)
           lor (if vertical_retrace t then 0x40 else 0)
           lor (if horizontal_retrace t then 0x20 else 0))
          lor (if t.cmd_bd then 0x10 else 0)
          lor 0x0e
        in
        if not t.tx_active then t.cmd_tr <- false;
        v
      | 7 ->
        let v = t.regs.(44) in
        if lmcm_active t then lmcm_fetch t else t.cmd_tr <- false;
        v
      | 8 -> t.srch_x land 0xff
      | 9 ->
        t.cmd_bd <- false;
        ((t.srch_x lsr 8) land 1) lor 0xfe
      | _ -> 0xff
    in
    t.latch_first <- true;
    s
  | _ -> 0xff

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

(* 프레임 끝에서 S#0 의 스프라이트 비트를 갱신한다. 충돌(bit5)은 읽기 전까지
   쌓이고, 5번째 스프라이트(bit6 + 하위 5비트 번호)는 읽기 전까지 처음 값이
   남는다. 5번째가 없으면 하위 5비트는 목록을 끝낸 번호(종결자가 없으면
   31)다. 스프라이트를 처리하지 않는 상태(SPD, 표시 끔, 텍스트)는 31.
   플래그는 프레임이 끝날 때의 VRAM 으로 한 번에 계산한다 — 화면 중간에
   속성 테이블을 바꾸는 게임은 그 줄의 충돌을 놓친다. *)
let sprite_status t s0 =
  let with_low n = (s0 land lnot 0x1f) lor n in
  let frozen = s0 land 0x40 <> 0 in
  match sprite_mode t with
  | Some mode when t.regs.(8) land 0x02 = 0 && t.regs.(1) land 0x40 <> 0 ->
      let scan =
        Sprites.scan (sprite_env t mode)
          ~opaque0:(t.regs.(8) land 0x20 <> 0)
          ~lines:(visible_lines t)
      in
      let s0 = if scan.collided then s0 lor 0x20 else s0 in
      if frozen then s0
      else (
        match scan.fifth with
        | Some i -> (s0 land lnot 0x1f) lor 0x40 lor i
        | None -> (s0 land lnot 0x1f) lor min 31 scan.stop)
  | _ -> if frozen then s0 else with_low 0x1f

(* 줄 안의 위치 (Z80 사이클 = openMSX 21MHz 틱 / 6, 가로 보정 기본값 7).
   표시가 시작되는 왼쪽 가장자리는 VDP::getLeftSprites = 100+102+56 틱(글자
   모드는 +9*4), 오른쪽 가장자리는 거기서 1024 틱(글자 모드 960) 뒤다. 줄 인터
   럽트(S#1 FH)는 오른쪽 가장자리에서 걸린다 (VDP::scheduleHScan 의
   horizontalScanOffset 에 getRightBorder 가 들어 있다). *)
let is_text_timing t =
  match display_mode t with Text1 | Text2 -> true | _ -> false

let left_edge_cycle t = if is_text_timing t then 49 else 43
let right_edge_cycle t = if is_text_timing t then 203 else 214

let capture_line t =
  if t.line < max_snap_lines then begin
    Array.blit t.regs 0 t.line_regs (t.line * reg_count) reg_count;
    Array.blit t.palette 0 t.line_pal (t.line * 16) 16;
    t.line_seen.(t.line) <- true
  end

(* 모든 표시 줄을 지금 값으로 채운다 — 상태 복원 직후. *)
let fill_all_lines t =
  for y = 0 to max_snap_lines - 1 do
    Array.blit t.regs 0 t.line_regs (y * reg_count) reg_count;
    Array.blit t.palette 0 t.line_pal (y * 16) 16;
    t.line_seen.(y) <- true
  done

let advance t ~cycles =
  advance_command t ~cycles;
  let hit = ref false in
  (* 줄 하나 안에서 from..upto 사이클을 지나는 동안 일어나는 일: 표시 시작
     가장자리를 지나면 그 줄의 레지스터를 잡고, 오른쪽 가장자리를 지날 때 줄
     인터럽트 줄이면 S#1 bit0 을 세운다. FH 플래그는 IE1(R#0 bit4) 이 켜져
     있을 때만 래치된다 — V9938 정본(openMSX execHScan: "if (controlRegs[0] &
     0x10)"). IE1 없이도 세우면 IE1=0 으로 라인 인터럽트를 쓰지 않는 게임이
     매 프레임 S#1 읽기에서 1 을 본다. 비교 줄은 R#19 - R#23 (openMSX
     scheduleHScan: 표시 줄 카운터가 R#19 - R#23 과 같을 때). *)
  let line_events ~from ~upto =
    if from < left_edge_cycle t && upto >= left_edge_cycle t then capture_line t;
    if
      from < right_edge_cycle t && upto >= right_edge_cycle t
      && t.regs.(0) land 0x10 <> 0
      && t.line < visible_lines t
      && t.line = (t.regs.(19) - t.regs.(23)) land 0xff
    then begin
      t.status1 <- t.status1 lor 1;
      t.int_pending <- true;
      hit := true
    end
  in
  let from = t.cycle_in_line in
  t.cycle_in_line <- from + cycles;
  line_events ~from ~upto:t.cycle_in_line;
  while t.cycle_in_line >= cycles_per_line do
    t.cycle_in_line <- t.cycle_in_line - cycles_per_line;
    t.line <- t.line + 1;
    if t.line = visible_lines t then begin
      t.status0 <- sprite_status t t.status0 lor 0x80;
      t.int_pending <- true;
      hit := true
    end;
    if t.line >= frame_lines t then begin
      t.line <- 0;
      t.pal <- t.regs.(9) land 0x02 <> 0
    end;
    line_events ~from:0 ~upto:t.cycle_in_line
  done;
  !hit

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
  ((frame_lines t - t.line) * cycles_per_line) - t.cycle_in_line

let write_log t =
  let n = min t.wlog_i 65536 in
  let out = ref [] in
  for k = 1 to n do
    out := t.wlog.((t.wlog_i - k) land 65535) :: !out
  done;
  !out

(* 모드 판정 (V9938 모드표: M5=R0bit3, M4=R0bit2, M3=R0bit1,
   M2=R1bit3, M1=R1bit4). G4 비트맵 = MSX2 SCREEN5 (M4+M3),
   베이스는 R#2 의 A16/A15 (bit6/5) × 32K — 하위 5비트는 11111 고정. *)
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
      let indices, _ = Sprites.entries e in
      let px = Array.make 256 (-1) in
      for line = lo to hi - 1 do
        let rows, _ = Sprites.displayed e indices line in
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

let dims_of t =
  match display_mode t with
  | Graphic4 | Graphic5 | Graphic6 | Graphic7 ->
      ((bitmap_layout t).width, if t.regs.(9) land 0x80 = 0 then 192 else 212)
  | Text2 -> (512, if t.regs.(9) land 0x80 = 0 then 192 else 212)
  | _ -> (256, 192)

(* 줄 [lo, hi) 를 t 의 레지스터·팔레트로 img 에 그린다. 모드·해상도는 호출자가
   정한 w, h 와 같아야 한다. *)
let render_lines t img ~w ~lo ~hi =
  let put x y c =
    let (r, g, b) = palette_rgb t c in
    let i = (y * w + x) * 3 in
    Bytes.set img i (Char.chr r);
    Bytes.set img (i + 1) (Char.chr g);
    Bytes.set img (i + 2) (Char.chr b)
  in
  (* 타일·비트맵·텍스트 픽셀의 컬러 0 은 R#8 bit5(TP)=0 이면 R#7 하위 4비트가
     가리키는 백드롭 색이다. 텍스트는 TP 와 무관하게 늘 백드롭이다(SCREEN8 은
     TP 를 쓰지 않아 이 함수를 거치지 않는다). SCREEN6(2비트 픽셀)은 R#7 을 두 팔레트 번호로 나눠
     짝수·홀수 픽셀에 하나씩 쓴다(openMSX SDLRasterizer::precalcColorIndex0). *)
  let backdrop = t.regs.(7) land 0x0f in
  let mode_now = display_mode t in
  let tp_clear = mode_text t || t.regs.(8) land 0x20 = 0 in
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
      (* R#2 비트 6-5 가 256줄짜리 페이지를 고른다. SCREEN7/8 은 한 줄이 두 배라
         페이지가 둘뿐이고 비트 5 만 쓴다 — 1 페이지는 0x3F 다 (openMSX
         SDLRasterizer 의 pageMaskOdd 가 평면 배치에서 비트 6 을 버린다). *)
      let page_count = if layout.planar then 2 else 4 in
      let page = ((r.(2) lsr 5) land (page_count - 1)) * 256 in
      for y = lo to hi - 1 do
        let vy = page + ((y + r.(23)) land 255) in
        for x = 0 to w - 1 do
          let color = point t false x vy in
          if display_mode t = Graphic7 then begin
            (* SCREEN8 byte = GGGRRRBB, one byte per native pixel. *)
            let r, g, b = graphic7_rgb color in
            let i = (y * w + x) * 3 in
            Bytes.set img i (Char.chr r);
            Bytes.set img (i + 1) (Char.chr g);
            Bytes.set img (i + 2) (Char.chr b)
          end else put_px x y color
        done
      done;
      let put_sprite =
        if display_mode t = Graphic7 then (fun x y c ->
          let r, g, b = grb_to_rgb graphic7_sprite_palette.(c land 15) in
          let i = (y * w + x) * 3 in
          Bytes.set img i (Char.chr r);
          Bytes.set img (i + 1) (Char.chr g);
          Bytes.set img (i + 2) (Char.chr b))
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
    else if display_mode t = Text2 then begin
      (* TEXT2: 80 columns of 6×8 cells in a 512-wide frame, 16px of R#7
         background on each side. The name table is 80 bytes a row at
         (R#2 bits 6-2) × 0x400; with LN (R#9 bit 7) the 212 lines show 26.5
         rows, the last one cut. The blink colour table (R#3, R#10, R#12,
         R#13) is not drawn. *)
      let nt = (r.(2) land 0x7c) lsl 10 in
      let pt = (r.(4) land 0x3f) lsl 11 in
      let fg = (r.(7) lsr 4) land 0xf and bg = r.(7) land 0xf in
      for y = lo to hi - 1 do
        for x = 0 to 15 do put x y bg done;
        for x = w - 16 to w - 1 do put x y bg done
      done;
      for row = lo / 8 to (hi - 1) / 8 do
        for col = 0 to 79 do
          let ch = vr (nt + row * 80 + col) in
          for py = 0 to 7 do
            let y = row * 8 + py in
            if y >= lo && y < hi then begin
              let pat = vr (pt + ch * 8 + ((py + r.(23)) land 7)) in
              for px = 0 to 5 do
                let x = 16 + col * 6 + px in
                if (pat lsr (7 - px)) land 1 = 1 then put x y fg else put x y bg
              done
            end
          done
        done
      done
    end
    else if mode_text t then begin
      (* TEXT1: 40×24, 6×8 셀 — 좌우 8px 는 R7 배경색. *)
      let nt = (r.(2) land 0x7f) lsl 10 in
      let pt = (r.(4) land 0x3f) lsl 11 in
      let fg = (r.(7) lsr 4) land 0xf and bg = r.(7) land 0xf in
      for y = lo to hi - 1 do
        for x = 0 to 7 do put_px x y bg done;
        for x = w - 8 to w - 1 do put_px x y bg done
      done;
      (* R#23 은 글자 줄 안에서만 움직인다: 행은 그대로, 행 안의 줄만
         (줄 + R#23) mod 8 이 된다 (openMSX CharacterConverter::renderText1). *)
      for row = lo / 8 to (hi - 1) / 8 do
        for col = 0 to 39 do
          let ch = vr (nt + row * 40 + col) in
          for py = 0 to 7 do
            let y = row * 8 + py in
            if y >= lo && y < hi then begin
              let pat = vr (pt + ch * 8 + ((py + r.(23)) land 7)) in
              for px = 0 to 5 do
                let x = 8 + col * 6 + px in
                if (pat lsr (7 - px)) land 1 = 1 then put_px x y fg else put_px x y bg
              done
            end
          done
        done
      done
    end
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

(* 줄 y 의 레지스터·팔레트를 가진 VDP 사본. 한 번도 잡히지 않은 줄은 지금 값이다.
   VRAM 은 공유한다 (읽기만 한다). *)
let line_view t y =
  if y < max_snap_lines && t.line_seen.(y) then
    { t with
      regs = Array.sub t.line_regs (y * reg_count) reg_count;
      palette = Array.sub t.line_pal (y * 16) 16 }
  else { t with regs = Array.copy t.regs; palette = Array.copy t.palette }

let same_line_state t a b =
  let seen y = y < max_snap_lines && t.line_seen.(y) in
  if not (seen a && seen b) then not (seen a || seen b)
  else begin
    let eq = ref true in
    for i = 0 to reg_count - 1 do
      if t.line_regs.((a * reg_count) + i) <> t.line_regs.((b * reg_count) + i) then eq := false
    done;
    for i = 0 to 15 do
      if t.line_pal.((a * 16) + i) <> t.line_pal.((b * 16) + i) then eq := false
    done;
    !eq
  end

(* 해상도와 모드는 프레임 첫 줄의 값을 따른다. 프레임 중간에 모드를 바꾸는
   화면 분할은 그리지 않는다. *)
let frame_dims t = dims_of (line_view t 0)

let frame_rgb t =
  let first = line_view t 0 in
  let w, h = dims_of first in
  let img = Bytes.make (w * h * 3) '\000' in
  let mode_bits = [ (0, 0x0e); (1, 0x18); (9, 0x80) ] in
  let rec groups lo =
    if lo < h then begin
      let hi = ref (lo + 1) in
      while !hi < h && same_line_state t lo !hi do incr hi done;
      let v = line_view t lo in
      List.iter
        (fun (r, mask) ->
          v.regs.(r) <- (first.regs.(r) land mask) lor (v.regs.(r) land lnot mask))
        mode_bits;
      render_lines v img ~w ~lo ~hi:!hi;
      groups !hi
    end
  in
  groups 0;
  Bytes.to_string img

let write_state w t =
  State_codec.put_int_array w t.regs;
  State_codec.put_bytes w t.vram;
  State_codec.put_int_array w t.palette;
  State_codec.put_bool w (Option.is_some t.pal_first);
  Option.iter (State_codec.put_int w) t.pal_first;
  State_codec.put_int w t.addr;
  State_codec.put_int w t.latch_lo;
  State_codec.put_int w t.read_buf;
  State_codec.put_int w t.pal_idx;
  State_codec.put_int w t.status0;
  State_codec.put_int w t.status1;
  (* Legacy states encode an NTSC line directly. The PAL range stores the
     current frame latch independently of the next frame's R#9 setting. *)
  State_codec.put_int w (if t.pal then ntsc_lines + t.line else t.line);
  State_codec.put_int w t.cycle_in_line;
  State_codec.put_int w t.tx_dx;
  State_codec.put_int w t.tx_adx;
  State_codec.put_int w t.tx_anx;
  State_codec.put_int w t.tx_nx;
  State_codec.put_int w t.tx_dy;
  State_codec.put_int w t.tx_ny;
  State_codec.put_bool w t.write_mode;
  State_codec.put_bool w t.latch_first;
  State_codec.put_bool w t.int_pending;
  State_codec.put_bool w t.cmd_ce;
  State_codec.put_bool w t.tx_active;
  State_codec.put_bool w t.tx_hm;
  State_codec.put_bool w t.cmd_tr;
  State_codec.put_bool w t.tx_pending

let write_search_state w t =
  State_codec.put_bool w t.cmd_bd;
  State_codec.put_int w t.srch_x

let write_command_time w t =
  State_codec.put_int w (timed_code t.cmd_kind);
  State_codec.put_int w t.cmd_wait;
  State_codec.put_int w t.cmd_left

let read_state r t =
  State_codec.fill_int_array r ~min:0 ~max:255 t.regs;
  let vram = State_codec.get_bytes r in
  if Bytes.length vram <> Bytes.length t.vram then State_codec.fail "invalid VRAM size";
  Bytes.blit vram 0 t.vram 0 (Bytes.length vram);
  State_codec.fill_int_array r ~min:0 ~max:0x777 t.palette;
  fill_all_lines t;
  t.pal_first <- (if State_codec.get_bool r then Some (State_codec.get_int r ~min:0 ~max:255) else None);
  t.addr <- State_codec.get_int r ~min:(0) ~max:16383;
  t.latch_lo <- State_codec.get_int r ~min:(0) ~max:255;
  t.read_buf <- State_codec.get_int r ~min:(0) ~max:255;
  t.pal_idx <- State_codec.get_int r ~min:(0) ~max:15;
  t.status0 <- State_codec.get_int r ~min:(0) ~max:255;
  t.status1 <- State_codec.get_int r ~min:(0) ~max:255;
  let saved_line = State_codec.get_int r ~min:0 ~max:(ntsc_lines + pal_lines - 1) in
  t.pal <- saved_line >= ntsc_lines;
  t.line <- if t.pal then saved_line - ntsc_lines else saved_line;
  t.cycle_in_line <- State_codec.get_int r ~min:(0) ~max:227;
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
  t.int_pending <- State_codec.get_bool r;
  t.cmd_ce <- State_codec.get_bool r;
  t.tx_active <- State_codec.get_bool r;
  t.tx_hm <- State_codec.get_bool r;
  t.cmd_tr <- State_codec.get_bool r;
  t.tx_pending <- State_codec.get_bool r;
  t.cmd_bd <- false;
  t.srch_x <- 0;
  if t.tx_active && (t.tx_nx = 0 || t.tx_anx = 0 || t.tx_anx > t.tx_nx || t.tx_ny = 0) then
    State_codec.fail "invalid active VDP transfer"

let read_search_state r t =
  t.cmd_bd <- State_codec.get_bool r;
  t.srch_x <- State_codec.get_int r ~min:(-1024) ~max:2047

let read_command_time r t =
  t.cmd_kind <- timed_of_code (State_codec.get_int r ~min:0 ~max:max_int);
  t.cmd_wait <- State_codec.get_int r ~min:0 ~max:command_start_ticks;
  t.cmd_left <- State_codec.get_int r ~min:0 ~max:(max_units * unit_scale);
  if t.cmd_left > 0 && not t.cmd_ce then State_codec.fail "invalid active VDP command"
