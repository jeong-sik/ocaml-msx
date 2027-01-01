(** V9938 — TMS9918 호환 표면(텍스트/G1/G2) + 비트맵 렌더(G4~G7), 스프라이트,
    블록 명령(LMMV/HMMV/HMMM/YMMM/LMMM), POINT/SRCH/LINE, CPU 동기 전송
    (LMMC/HMMC/LMCM), 레지스터·VRAM 래치, 팔레트, VBlank·라인 인터럽트.
    명령 엔진은 표시가 비워 둔 VRAM 슬롯({!Vdp_slots})마다 한 번씩 읽거나 쓴다.
    끝날 때까지 CE 가 서 있고, 그 사이 CPU 는 덜 끝난 VRAM 을 본다. CPU 의 VRAM
    접근은 엔진의 슬롯을 하나 가져간다. CPU 동기 전송은 CPU 의 속도로 가고 TR 은
    항상 준비 상태다. *)

type t

val create : unit -> t
(** 막 켠 VDP. 프레임이 시작되는 줄에 있다: 표시 줄 0 의 42 줄 위다. *)

val io_write : t -> port:int -> int -> unit
(** 0x98 VRAM 데이터 쓰기 / 0x99 주소·레지스터(두 바이트) / 0x9A 팔레트(두
    바이트) / 0x9B 간접 레지스터. 0x99 와 0x9A 의 첫 바이트와 0x9B 의 바이트는
    래치 하나에 들어간다: 두 바이트 사이에 다른 포트를 쓰면 둘째 바이트는 나중에
    쓴 값과 짝이 된다 (openMSX [VDP::writeIO]). *)

val io_read : t -> port:int -> int
(** 0x98 VRAM 읽기(버퍼) / 0x99 R#15 가 고른 상태 레지스터. S#0 을 읽으면
    VBlank·5번째 스프라이트·충돌 비트가 지워지고, 하위 5비트는
    남는다. S#5 를 읽으면 충돌 좌표(S#3-S#6)가 지워진다. *)

val interrupt_accepted : t -> unit
(** CPU 가 VBlank 인터럽트를 받은 시점에 상태 레지스터 선택(R#15)을 0 으로
    되돌린다. 받지 못한 VBlank(DI 구간)는 선택을 건드리지 않는다. *)

val advance : t -> cycles:int -> unit
(** 경과 T-state 만큼 스캔라인을 진행한다. 줄은 수평 동기에서 시작한다.
    VBlank 시작(192 줄 또는 212 줄의 34 사이클, 왼쪽 테두리)에 S#0 F 가,
    줄 인터럽트(IE1 이 켜졌을 때 R#19 - R#23 줄의 214 사이클, 글자 모드는 209)에
    S#1 FH 가 선다. 인터럽트 선은 {!int_active} 가 이 둘로 정한다. 표시 줄마다 그
    줄의 표시가 시작된 사이클(43, 글자 모드 49)이 지나면 레지스터와 팔레트를 잡아
    두고 VRAM 쓰기가 어디까지 왔는지 적는다 — {!frame_rgb} 가 줄마다 그때의
    값으로 그린다.

    화면 모드, 화면 끔(R#1 BL), 스프라이트 끔(R#8 SPD), 가로 위치(R#18 아래
    4비트)는 쓴 즉시가 아니라 다음에 오는 줄의 24 사이클에 바뀐다. 그 전까지
    화면, 명령 엔진, VRAM 주소가 모두 옛 값을 따른다. *)

val is_pal : t -> bool
(** 지금 프레임이 PAL(313줄, R#9 bit1)인가. 프레임이 시작될 때 R#9 의 값을
    읽어 두므로 프레임 중간에 R#9 를 바꿔도 다음 프레임부터 바뀐다. *)

val cycles_to_frame_end : t -> int
(** 지금 프레임이 끝날 때까지 남은 사이클. 프레임은 화면 위 테두리에서 시작해
    늘 262 줄 또는 313 줄이다. R#9 LN 과 R#18 은 그 안에서 화면의 자리만
    옮긴다. *)

val int_active : t -> bool
(** 인터럽트 라인 상태 — IE 가 켜져 있고 status0 비트7 이 서 있는 동안. *)

val frame_dims : t -> int * int
(** TEXT2 and SCREEN6/7 lines are 512 dots and those of the other modes 256. A
    picture that changes its mode on the way down is as wide as its widest line.
    R#9 LN on the first line selects 192 or 212 lines in all modes. *)

val frame_rgb : t -> string
(** 화면을 {!frame_dims} RGB (row-major, 채널 R,G,B) 로 렌더. 줄마다 마지막으로
    표시될 때의 VRAM, 레지스터, 팔레트로 그린다(한 번도 표시되지 않았으면 지금
    값). 그래서 화면 아래 테두리에서 다음 화면을 준비하는 쓰기는 보이지 않는다.
    모드도 줄마다 제 것이고, 512점 화면 안의 256점 줄은 점마다 둘씩 그린다.
    상태를 복원하면 모든 줄이 지금 값이다.
    BLANK(R1 bit6) 꺼진 줄은 테두리 색(R#7)이다.

    보여 주는 자리는 R#18 = 0 일 때의 표시 영역이다. R#18 은 그 안에서 화면을
    옮기고, 드러난 가장자리는 테두리 색이다. 가로는 줄마다, 세로는 화면마다
    바뀐다. *)

val vram : t -> Bytes.t
(** VRAM 원본 — 하네스 검사용. *)

val palette_rgb : t -> int -> int * int * int
(** 팔레트 색 인덱스의 RGB — 렌더 판정 하네스용. *)

val tx_state : t -> bool * int * int * int * int
(** (전송 중, transfer 횟수, 남은 줄, 줄 내 남은 바이트, 현재 Y). *)

val cmd_history : t -> (int * int * int * int) list
(** 최근 명령 발행 (CMR, DX, DY, NY) 32개 — 시간 순. *)

val regs : t -> int array
(** 레지스터 0-46 — 하네스 검사용. *)

val status0 : t -> int
(** S#0 현재값 — 인터럽트 디버깅용. *)

val line_now : t -> int * int
(** (현재 라인, 라인 내 사이클) — 인터럽트 미발사 진단용. 라인은 표시 줄 0
    부터 세는 표시 줄 카운터다. 화면 아래에서도 계속 세다가 다음 화면 위
    테두리에서 음수로 돌아간다. *)

val write_log : t -> (int * int * int) list
(** 최근 4096 포트 쓰기 (port, 래치주소, 값) — 부트 디버깅용. *)

(** V9938 화면 모드 — R#0 bits1-3 (M3 M4 M5) 와 R#1 bits3-4 (M2 M1). 표에
    없는 조합은 5비트 코드(M1=bit0 … M5=bit4)를 든 [Undefined]. *)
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

val display_mode : t -> display_mode
val display_mode_to_string : display_mode -> string

val vram_read : t -> int -> int
(** VRAM 셀 한 바이트 (주소는 17비트로 감싼다) — 관측자용. R#8 VR=0 의
    주소 마스크와 G6/G7 평면 배치를 거치지 않은 물리 셀이다. *)

(** An entry of the sprite table. [x] and [y] are its bytes: the sprite starts a
    line below [y], and 32 dots left of [x] with bit 7 of [colour]. [colour] is
    the byte of its top row; from SCREEN 4 on each row has its own. *)
type sprite = { index : int; x : int; y : int; pattern : int; colour : int }

(** The names on a display line: 40 in TEXT1, 80 in TEXT2, 32 in MULTICOLOR and
    GRAPHIC1 to 3, and none in the bitmap modes. *)
type row = { mode : display_mode; names : string }

(** What the tables behind {!frame_rgb} held when its last line was drawn. What the
    program has written since for the next picture is not in it.

    [rows] are those of every eighth line from the top: 24, or 27 in 212 lines. Each
    is found with the registers of its line, R#23 among them, so a screen in two
    parts has the names of both. [sprites] has the entries before the end mark of the table that the first
    line with sprites uses, and none without such a line. *)
type shown = { rows : row list; sprites : sprite list }

val shown : t -> shown

val shown_text : t -> string
(** The names of {!shown} as letters, a line for every row. Name 0 is a space, and
    a name that is not printable ASCII a dot. Empty if no row has names. *)

(** Internal state codec; read only into a fresh unpublished VDP.
    Debug write history and global diagnostic counters are not execution state. *)
val write_state : State_codec.writer -> t -> unit

val read_state : State_codec.reader -> t -> unit

(** Where the R#13 blink is and which field shows. {!write_state} does not hold
    it: a VDP read without it is at the start of the blink's ON period. *)
val write_blink : State_codec.writer -> t -> unit

val read_blink : State_codec.reader -> t -> unit

(** Where the frame and its display line counter are. {!write_state} has only the
    line, from which a VDP read without this works them out: its picture is where
    R#18 says. *)
val write_frame : State_codec.writer -> t -> unit

val read_frame : State_codec.reader -> t -> unit

val read_adjust : State_codec.reader -> t -> unit
(** What the builds before {!write_frame} saved: how far down R#18 had moved
    the picture and the next one. *)

(** The register bits that wait for the next line. {!write_state} does not hold
    them: a VDP read without them has none waiting. *)
val write_waiting : State_codec.writer -> t -> unit

val read_waiting : State_codec.reader -> t -> unit

(** The place of the last sprite collision, and what S#0 has told of this
    line's sprites. {!write_state} does not hold them: a VDP read without them
    has neither. *)
val write_sprites : State_codec.writer -> t -> unit

val read_sprites : State_codec.reader -> t -> unit

val write_search_state : State_codec.writer -> t -> unit
val read_search_state : State_codec.reader -> t -> unit

(** The command the engine runs and how far it is. {!write_state} does not hold
    it. Read it after {!read_state}, which gives the clock it is checked
    against. *)
val write_engine : State_codec.writer -> t -> unit

val read_engine : State_codec.reader -> t -> unit

(** The section that builds with an averaged command time saved in its place.
    They wrote a command's whole result when it started, so nothing of it is
    left to run. *)
val read_finished_command : State_codec.reader -> t -> unit
