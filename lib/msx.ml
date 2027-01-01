(* MSX2 머신 배선 (C-BIOS 구성):
   슬롯0 = main ROM 32KB(페이지0·1) + logo ROM 16KB(페이지2)
   슬롯3-0 = sub ROM 16KB, 슬롯3-2 = RAM 매퍼(512KB)
   PPI A(0xA8) 가 페이지→슬롯을, 0xFFFF 가 슬롯3 의 2차를 고른다.
   포트: VDP 0x98-0x9B, PPI 0xA8-0xAB, PSG 0xA0-0xA2, 매퍼 0xFC-0xFF,
   MSX-MUSIC(YM2413) 0x7C-0x7D. *)

(* RAM 매퍼 포트(0xFC-0xFF) 쓰기 — 세그먼트 스왑 관찰용. 페이지별 쓰기 수. *)
let mapper_writes : int array = Array.make 4 0

type key =
  | Up | Down | Left | Right | Space | Trigger_a | Trigger_b
  | Shift | Ctrl | Graph
  | Esc | Return | Function of int | Char of char | Backspace | Select

(* 논리 키가 닿는 자리. 키보드 매트릭스 (행 0-10, 비트 0-7) 의 정본은
   openMSX share/unicodemaps/unicodemap.int (국제 배열, <ROW><COL>).
   행 7: ESC(2)·TAB(3)·BS(5)·SELECT(6)·RETURN(7).
   글자는 대소문자를 같은 키로 본다 — SHIFT 는 매트릭스의 다른 키(행 6 비트 0)라
   별도 키로 두고, SHIFT+글자 는 둘을 동시에 눌러 만든다. Shift/Ctrl/Graph 는
   행 6 의 모디파이어(비트 0/1/2). 조이스틱 1 은 PSG R#14 의 비트로 읽힌다:
   방향 0-3(위·아래·왼·오), 트리거 4-5 (전부 active-low). 방향키는 커서(매트릭스
   행 8)와 조이스틱 방향 비트를 함께 구동한다(Matrix_joy) — GTSTCK(0) 게임(커서
   읽기)과 GTSTCK(1)·PSG 직독 게임(조이스틱 읽기)을 한 키로 커버한다. 표에 없는
   글자와 F6 이상은 Unmapped. *)
type key_target =
  | Matrix of int * int
  | Joy1_bit of int
  | Matrix_joy of (int * int) * int
  | Unmapped

let key_rows = 11

let key_target = function
  | Up -> Matrix_joy ((8, 5), 0)
  | Down -> Matrix_joy ((8, 6), 1)
  | Left -> Matrix_joy ((8, 4), 2)
  | Right -> Matrix_joy ((8, 7), 3)
  | Space -> Matrix (8, 0)
  | Esc -> Matrix (7, 2)
  | Return -> Matrix (7, 7)
  | Backspace -> Matrix (7, 5)
  | Shift -> Matrix (6, 0)
  | Ctrl -> Matrix (6, 1)
  | Graph -> Matrix (6, 2)
  | Select -> Matrix (7, 6)
  | Function 1 -> Matrix (6, 5)
  | Function 2 -> Matrix (6, 6)
  | Function 3 -> Matrix (6, 7)
  | Function 4 -> Matrix (7, 0)
  | Function 5 -> Matrix (7, 1)
  | Function _ -> Unmapped
  | Trigger_a -> Joy1_bit 4
  | Trigger_b -> Joy1_bit 5
  | Char c -> (
    match Char.uppercase_ascii c with
    | '0' .. '7' as d -> Matrix (0, Char.code d - Char.code '0')
    | '8' -> Matrix (1, 0)
    | '9' -> Matrix (1, 1)
    | '-' -> Matrix (1, 2)
    | '=' -> Matrix (1, 3)
    | '\\' -> Matrix (1, 4)
    | '[' -> Matrix (1, 5)
    | ']' -> Matrix (1, 6)
    | ';' -> Matrix (1, 7)
    | '\'' -> Matrix (2, 0)
    | '`' -> Matrix (2, 1)
    | ',' -> Matrix (2, 2)
    | '.' -> Matrix (2, 3)
    | '/' -> Matrix (2, 4)
    | 'A' -> Matrix (2, 6)
    | 'B' -> Matrix (2, 7)
    | 'C' .. 'J' as l -> Matrix (3, Char.code l - Char.code 'C')
    | 'K' .. 'R' as l -> Matrix (4, Char.code l - Char.code 'K')
    | 'S' .. 'Z' as l -> Matrix (5, Char.code l - Char.code 'S')
    | ' ' -> Matrix (8, 0)
    | _ -> Unmapped)

type machine = { ram_kb : int; vram_kb : int; roms : string list }

(* MegaROM cartridge mappers. A cart larger than 32KB (or a 32KB one built for a
   mapper) can't sit flat in the 0x4000-0xBFFF window; it shows one of its
   segments per window and swaps them when the running code writes a bank
   register. [Plain] is a ROM of up to 64KB with no banking, laid out as its
   [plain_layout] says. The next four are the common mappers (openMSX RomKonami /
   RomKonamiSCC / RomAscii8 / RomAscii16);
   a Konami SCC cart also carries the SCC sound chip ([scc]). [Scc_cart] is
   openMSX's empty Konami SCC cartridge (extension "scc"): the SCC mapper with
   no ROM. [Scc_plus] is Konami's SCC+ sound cartridge: RAM in [cart], its
   mapper registers in [cart_banks] and its mode register in
   [scc_plus_mode] (see Scc_plus). [Neo8] and [Neo16] are
   the NEO flash carts' mappers (openMSX RomNeo8 / RomNeo16): 16-bit bank
   registers over 8KB / 16KB windows, so a ROM can be megabytes long. [Generic8] and
   [Generic16] (openMSX RomGeneric8kB / RomGeneric16kB) take a bank from a write
   anywhere in the window it selects. [Ascii8_sram] and [Ascii16_sram] are the ASCII
   carts with battery RAM (openMSX RomAscii8_8 / RomAscii16_2). [R_type],
   [Harry_fox], [Cross_blaim], [Wonder_kid] and [Super_lode_runner] are the 16KB
   mappers of one game each (openMSX RomRType and so on). [Majutsushi] is [Konami]
   with an 8-bit DAC at 0x5000-0x5FFF (openMSX RomMajutsushi). [Ram64] is no ROM at
   all: 64KB of RAM over the whole slot (openMSX's ram64k extension), held in
   [cart] so a save keeps its contents. *)
type ascii8_sram = Ascii8_2kb | Ascii8_8kb | Koei | Wizardry
type ascii16_sram = Ascii16_2kb | Ascii16_8kb

(* Where a plain ROM starts: at the 16KB page its "AB" header points into
   ([plain_rom_first_page]), or at a fixed address *)
type plain_start = Header | At_0000 | At_4000 | At_8000 | At_c000

(* The 16KB pages openMSX RomPageNN fills, named as its ROM types are *)
type plain_pages =
  | Page0 | Page1 | Page01 | Page2 | Page12 | Page012 | Page3 | Page23 | Page123 | Page0123

(* How a plain ROM fills its slot. [Mirrored] places it from its start and
   repeats it over the rest of the 64KB; [Normal] leaves the rest unmapped
   (openMSX RomPlain). [Pages] fills the named pages, lowest first, with the 8KB
   banks of the ROM in order, over again when they run out, and leaves the other
   pages unmapped (openMSX RomPageNN). *)
type plain_layout = Mirrored of plain_start | Normal of plain_start | Pages of plain_pages

type cart_mapper =
  | Plain of plain_layout | Konami | Konami_scc | Ascii8 | Ascii16 | Ascii8_sram of ascii8_sram
  | Ascii16_sram of ascii16_sram | Generic8 | Generic16 | R_type | Harry_fox | Cross_blaim
  | Wonder_kid | Super_lode_runner | Majutsushi | Neo8 | Neo16 | Ram64 | Scc_cart
  | Scc_plus of Scc_plus.kind

let plain_layouts =
  let starts = [ Header; At_0000; At_4000; At_8000; At_c000 ] in
  let pages = [ Page0; Page1; Page01; Page2; Page12; Page012; Page3; Page23; Page123; Page0123 ] in
  List.map (fun start -> Mirrored start) starts
  @ List.map (fun start -> Normal start) starts
  @ List.map (fun pages -> Pages pages) pages

let mappers =
  List.map (fun layout -> Plain layout) plain_layouts
  @
  [ Konami; Konami_scc; Ascii8; Ascii16; Ascii8_sram Ascii8_2kb; Ascii8_sram Ascii8_8kb;
    Ascii8_sram Koei; Ascii8_sram Wizardry; Ascii16_sram Ascii16_2kb; Ascii16_sram Ascii16_8kb;
    Generic8; Generic16; R_type; Harry_fox; Cross_blaim; Wonder_kid; Super_lode_runner; Majutsushi;
    Neo8; Neo16; Ram64; Scc_cart; Scc_plus Snatcher; Scc_plus Sd_snatcher; Scc_plus Expanded ]

(* Saved states hold these names, so a name stays with its mapper. The plain
   ones are openMSX's type names in lower case, but for its "Mirrored". *)
let mapper_name = function
  | Plain (Mirrored Header) -> "plain"
  | Plain (Mirrored At_0000) -> "mirrored0000"
  | Plain (Mirrored At_4000) -> "mirrored4000"
  | Plain (Mirrored At_8000) -> "mirrored8000"
  | Plain (Mirrored At_c000) -> "mirroredc000"
  | Plain (Normal Header) -> "normal"
  | Plain (Normal At_0000) -> "normal0000"
  | Plain (Normal At_4000) -> "normal4000"
  | Plain (Normal At_8000) -> "normal8000"
  | Plain (Normal At_c000) -> "normalc000"
  | Plain (Pages Page0) -> "page0"
  | Plain (Pages Page1) -> "page1"
  | Plain (Pages Page01) -> "page01"
  | Plain (Pages Page2) -> "page2"
  | Plain (Pages Page12) -> "page12"
  | Plain (Pages Page012) -> "page012"
  | Plain (Pages Page3) -> "page3"
  | Plain (Pages Page23) -> "page23"
  | Plain (Pages Page123) -> "page123"
  | Plain (Pages Page0123) -> "page0123"
  | Konami -> "konami"
  | Konami_scc -> "konami-scc"
  | Ascii8 -> "ascii8"
  | Ascii16 -> "ascii16"
  | Ascii8_sram Ascii8_2kb -> "ascii8sram2"
  | Ascii8_sram Ascii8_8kb -> "ascii8sram8"
  | Ascii8_sram Koei -> "koei"
  | Ascii8_sram Wizardry -> "wizardry"
  | Ascii16_sram Ascii16_2kb -> "ascii16sram2"
  | Ascii16_sram Ascii16_8kb -> "ascii16sram8"
  | Generic8 -> "generic8"
  | Generic16 -> "generic16"
  | R_type -> "r-type"
  | Harry_fox -> "harryfox"
  | Cross_blaim -> "crossblaim"
  | Wonder_kid -> "wonderkid"
  | Super_lode_runner -> "superloderunner"
  | Majutsushi -> "majutsushi"
  | Neo8 -> "neo8"
  | Neo16 -> "neo16"
  | Ram64 -> "ram64"
  | Scc_cart -> "scc-cart"
  | Scc_plus Snatcher -> "scc+snatcher"
  | Scc_plus Sd_snatcher -> "scc+sd-snatcher"
  | Scc_plus Expanded -> "scc+expanded"

let takes_rom = function
  | Plain _ | Konami | Konami_scc | Ascii8 | Ascii16 | Ascii8_sram _ | Ascii16_sram _ | Generic8
  | Generic16 | R_type | Harry_fox | Cross_blaim | Wonder_kid | Super_lode_runner | Majutsushi
  | Neo8 | Neo16 ->
    true
  | Ram64 | Scc_cart | Scc_plus _ -> false

(* Cartridge slot 1. The NMS 8250's is empty; a PAC or an FM-PAC answers in
   its page 1 (openMSX puts the "pac" and "fmpac" extensions in slot 1 when
   slot 2 holds a cart). *)
type slot1 =
  | Empty_slot1
  | Pac_slot1 of Pac.t
  | Fmpac_slot1 of Fmpac.t
  | Msx_audio_slot1 of Msx_audio_bios.t

(* Where the disk interface sits. An NMS 8250 has it inside, in slot 3-3:
   its ROM in page 1, the WD2793 register window in every page. Slot 2 is
   then free for a game or a sound cartridge next to a disk game. *)
type disk_interface =
  | No_interface
      (* No interface ROM shows: no disk, or the warm-up replay before
         [boot_disk] mounts one. *)
  | Hle_interface
      (* The stub ROM ([hle_interface_rom]) in 3-3, whose entries the disk
         traps serve. *)
  | Real_interface of Bytes.t
      (* The caller's 16KB ROM in 3-3; its own code drives the WD2793
         model, and the traps stand back. *)
  | Cart_interface
      (* How formats 1-12 wired the stub: in the slot 2 cartridge buffer,
         showing in slot 2 and in 3-3 page 1, the window in both, the
         traps serving page 1 entries in slots 1 and 2. Only a restored
         state of those formats with a disk and a slot 2 buffer is wired
         so: its program found the interface there and keeps the slot ids
         it read. *)

(* A return address the RST 30h, CALSLT and BIOS-vector traps wait for,
   and the slot selection they put back there: the primary slot register,
   and the secondary one when the call changed it (an expanded slot 3
   target), as the BIOS CALSLT does. [continue_at] is where the caller goes
   on when the callee returns to [slot_return_trap] instead of to it. *)
type pending_return = {
  return_pc : int;
  saved_ppi_a : int;
  saved_slot3 : int option;
  continue_at : int option;
}

(* The RAM cartridge covers all four 16KB pages of its slot. *)
let ram_cart_bytes = 0x10000

type t = {
  cpu : Z80.t;
  vdp : Vdp.t;
  mutable vdp_ahead : int;
      (** cycles of the instruction in progress the VDP has already run. A
          port access runs it up to the access cycle first, as openMSX
          CPUCore READ_PORT/WRITE_PORT schedule up to that time; [step] runs
          the rest when the instruction ends. 0 between instructions. *)
  mutable main_rom : Bytes.t;
  mutable logo_rom : Bytes.t;
  mutable sub_rom : Bytes.t;
  mutable cart : Bytes.t;
  mutable cart_pages : int array;
      (** the 8KB bank of a [Plain] cart each 8KB page of the slot shows, -1 for
          an unmapped page. Derived from [cart] and [cart_mapper]; [set_cart]
          keeps the three together. *)
  mutable cart_mapper : cart_mapper;
  mutable slot1 : slot1;
  scc : Scc.t;
      (** The SCC of the cartridge in slot 2, when its mapper has one
          ([Konami_scc], [Scc_cart], [Scc_plus]); at power-up otherwise. *)
  mutable scc_plus_mode : int;  (** the SCC+ cartridge's mode register; 0 for others *)
  cart_banks : int array;
      (** bank registers. Konami/SCC/ASCII8 use [.(0)..(3)], one per 8KB window
          of 0x4000-0xBFFF; ASCII16 uses [.(0)]/[.(1)] as 16KB banks, and the
          generic mappers do as the ASCII ones. NEO8 uses
          [.(0)..(5)], one per 8KB region of 0x0000-0xBFFF, NEO16 [.(0)..(2)]
          per 16KB region; a NEO register holds 14 bits. *)
  mutable cart_sram : Bytes.t;
      (** the battery RAM of an [Ascii8_sram] or [Ascii16_sram] cart, as long as
          [cart_sram_size] says. Empty otherwise. *)
  mutable cart_dac : int;
      (** what the [Majutsushi] cart's DAC puts out, -128..127; 0 for others *)
  mutable cart_sram_bit : int;
      (** the bits of an [Ascii8_sram] cart's bank value that select its SRAM:
          the ROM's block count, 0x20 for a 256KB cart, or Wizardry's 0x80. *)
  mutable disk : Bytes.t;
      (** the floppy image, 512 bytes a sector (empty = no drive). The disk
          interface ROM itself rides in [cart]; see [load_disk]. *)
  mutable disk_dma : int;  (** BDOS transfer address, set by function 0x1A *)
  bdos_files : (int, Bytes.t * int) Hashtbl.t;
      (** FCB 주소 → (파일 내용, 읽은 위치) — BDOS 스텁의 서버 쪽 상태.
          로더가 여러 FCB 를 번갈아 열기 때문에 마지막 파일 하나로는
          부족하다 (삼국지2 는 _OPEN 을 6번 부른다). *)
  mutable frames : int;
  mutable rtc_reg : int;
      (** RTC(RP5C01) 의 어드레스 래치(포트 0xB4 로 선택한 레지스터 번호). *)
  rtc : Rtc.t;
      (** RP5C01 behind ports 0xB4/0xB5. A real MSX2 sub ROM writes values
          into it at boot and reads them back to check the chip (measured:
          nms8250_msx2sub 0x0431/0x0440 stores 0x0A in register 0 and
          compares), so reads must return what was written. *)
  mutable con_esc : int;
      (** VT52 escape-sequence state for the BDOS console: 0=plain, 1=after
          ESC, 2=after "ESC Y" (row byte next), 3=column byte next. *)
  mutable rst30_pending : pending_return list;
      (** RST 30h 인터슬롯의 복귀 대기, 최근 것 먼저. 워밍업 재생 경로(page0 =
          RAM)에서 디스크 로더가 쓰는 벡터를 트램페린이 대신 서기 위한 상태. *)
  mutable disk_interface : disk_interface;
      (** The disk interface's slot and ROM ({!type-disk_interface}). Its
          own slot keeps the WD2793 window out of slot 2: a real ROM kernel
          running with SP=0x7FFF (the MSX-DOS TPA habit) once pushed into a
          window seen through slot 2 (push -> motor register, pop ->
          DSKCHG) and looped 80,000 times in 0x02C0-0x02E3. *)
  fdc : Wd2793.t;
      (** The disk interface behind the 0x7FF8-0x7FFF window: the WD2793,
          drive A holding [disk] and an empty drive B. *)
  ram : Bytes.t;
  mutable mapper : int array;
  mutable ppi_a : int;
      (** The primary slot register: what the PPI port A pins drive. While
          port A is an output these pins are its latch. *)
  mutable ppi_c : int;  (** PPI port C latch. *)
  mutable ppi_ctrl : int;
      (** i8255 control word (openMSX I8255): bits 4, 1, 3 and 0 make port
          A, port B, port C high and port C low inputs; bits 6-5 and 2 pick
          mode 1 or 2, which MSX does not use. *)
  mutable ppi_latch_a : int;
      (** Port A's latch while port A is an input. The pins keep the value
          last output, so [ppi_a] stays as it was. *)
  mutable ppi_b : int;  (** Port B latch, read back while port B is an output. *)
  mutable ppi_row : int;
      (** The keyboard row the port C low pins hold while that half is an
          input: the latch's low nibble when the half last was an output. *)
  mutable ppi_c_high : int;
      (** What the port C high pins last drove, as a nibble (openMSX MSXPPI
          prevBits): all ones at power-on, then the latch's high nibble each
          time that half drives as an output. Bit 0 low runs the cassette
          motor. *)
  mutable slot3_sel : int;
  keys : bool array;  (** key_rows × 8, 눌림=true *)
  psg : int array;
  mutable psg_latch : int;
  mutable msx_music : bool;
      (** MSX-MUSIC is built in: its YM2413 takes ports 0x7C/0x7D and its
          ROM ([music_rom]) sits in slot 3-1, page 1. Set by {!create};
          {!restore} sets it to what the state says. *)
  mutable music_rom : Bytes.t;
      (** The MSX-MUSIC ROM, the fourth of [machine.roms]: empty when none
          was given, and then slot 3-1 reads as an empty bus. *)
  opll : int array;
      (** MSX-MUSIC's YM2413 registers 0x00-0x3F as written through ports
          0x7C/0x7D, at their {!Ym2413.canonical} index. The ports are
          write-only: nothing the CPU reads depends on these. All 0 while
          [msx_music] is false: nothing reaches them. *)
  mutable opll_latch : int;  (** the register number port 0x7C last took *)
  mutable y8950 : Y8950.t option;
      (** An MSX-AUDIO cartridge's Y8950, when one is plugged
          ({!insert_msx_audio}). Without the BIOS it answers on 0xC0/0xC1
          alone, in no slot, as openMSX's ROM-less "audio" extension; with
          the BIOS in slot 1, on 0xC0-0xC3 as 0x7FFF turns them on
          ({!msx_audio_port}). *)
  mutable moonsound : Moonsound.t option;
      (** A Moonsound's YMF278B, FM part on ports 0xC4-0xC7 and wave part
          on 0x7E/0x7F, when one is plugged ({!insert_moonsound}). It
          takes no slot. *)
  mutable audio : Msx_audio.t option;
      (** The sound observer {!start_audio} attaches. Not machine state:
          {!serialize} leaves it out, and nothing the machine does reads it. *)
  mutable joy1 : int;  (** 조이스틱 1 입력 6비트, active low — 빈 포트 0x3F *)
  mutable cassette : Cassette.deck option;
      (** The tape in the cassette deck. The motor is PPI port C bit 4, so
          the deck keeps no copy of it. *)
  cpu_ref : t option ref;
}

let rom_or_empty = function "" -> Bytes.make 0x4000 '\000' | s -> Bytes.of_string s

(* The window (0..3) a MegaROM shows at CPU address [a] of its slot, or -1 where
   the cart leaves the bus empty: an int, since every instruction fetched from a
   cartridge comes through here. 0x4000-0xBFFF is windows 0-3 for every mapper,
   but Super Lode Runner has only 2 and 3. Konami mirrors windows 0-1 at 0x0000
   and 2-3 at 0xC000, Konami SCC the other way round (openMSX RomKonami /
   RomKonamiSCC bankSwitch); most others leave both pages unmapped. NEO carts
   have six 8KB regions over 0x0000-0xBFFF, so for them the window is the region
   (0..5) and 0xC000-0xFFFF stays empty (openMSX RomNeo8 / RomNeo16 reset). A
   [Plain] cart has no bank registers: its window is the 8KB bank itself. *)
let cart_window m a =
  let page8 = a lsr 13 in
  let inside = page8 >= 2 && page8 < 6 in
  match m.cart_mapper with
  | Konami | Majutsushi ->
    if page8 < 2 then page8 else if inside then page8 - 2 else page8 - 4
  | Konami_scc ->
    if page8 < 2 then page8 + 2 else if inside then page8 - 2 else page8 - 6
  | Ascii8 | Ascii16 | Ascii8_sram _ | Ascii16_sram _ | Generic8 | Generic16 | R_type | Harry_fox ->
    if inside then page8 - 2 else -1
  | Cross_blaim ->
    (* While 0x8000-0xBFFF shows bank 1, pages 0 and 3 show it too. *)
    if inside then page8 - 2
    else if m.cart_banks.(1) <> 1 then -1
    else if page8 < 2 then page8 + 2
    else page8 - 4
  | Wonder_kid -> if page8 < 2 then page8 else if inside then page8 - 2 else -1
  | Super_lode_runner -> if page8 = 4 || page8 = 5 then page8 - 2 else -1
  | Neo8 | Neo16 -> if page8 < 6 then page8 else -1
  | Plain _ -> m.cart_pages.(page8)
  | Ram64 | Scc_cart | Scc_plus _ -> -1

(* A NEO register is 14 bits wide: an even address writes its low byte, an odd
   one the high six bits. *)
let neo_bank_max = 0x3fff

let neo_bank_write m reg a v =
  let old = m.cart_banks.(reg) in
  m.cart_banks.(reg) <-
    (if a land 1 = 0 then (old land 0x3f00) lor v else (old land 0xff) lor ((v land 0x3f) lsl 8))

type bank_size = Kb8 | Kb16

let bank_size = function
  | Ascii16 | Ascii16_sram _ | Generic16 | R_type | Harry_fox | Cross_blaim | Wonder_kid
  | Super_lode_runner | Neo16 -> Kb16
  | Plain _ | Konami | Konami_scc | Ascii8 | Ascii8_sram _ | Generic8 | Majutsushi | Neo8 | Ram64
  | Scc_cart | Scc_plus _ ->
    Kb8

let cart_rom_read m w off =
  let length = Bytes.length m.cart in
  (* A 16KB bank shows in two windows. *)
  let bank, size, within =
    match m.cart_mapper, bank_size m.cart_mapper with
    | Plain _, _ -> (w, 0x2000, off)
    | _, Kb8 -> (m.cart_banks.(w), 0x2000, off)
    | _, Kb16 -> (m.cart_banks.(w lsr 1), 0x4000, ((w land 1) * 0x2000) + off)
  in
  match m.cart_mapper with
  | Neo8 | Neo16 -> Char.code (Bytes.get m.cart (((bank * size) + within) mod length))
  | mapper ->
    let blocks = (length + size - 1) / size in
    (* RomBlocks masks an out-of-range bank and leaves unmapped bytes high. *)
    let mask = if mapper = Konami || mapper = Majutsushi then 31 else blocks - 1 in
    let block = if bank < blocks then bank else bank land mask in
    let offset = block * size + within in
    if block < blocks && offset < length then Char.code (Bytes.get m.cart offset)
    else 0xff

let cart_sram_size = function
  | Ascii8_sram Ascii8_2kb | Ascii16_sram Ascii16_2kb -> 0x800
  | Ascii8_sram (Ascii8_8kb | Wizardry) | Ascii16_sram Ascii16_8kb -> 0x2000
  | Ascii8_sram Koei -> 0x8000
  | Plain _ | Konami | Konami_scc | Ascii8 | Ascii16 | Generic8 | Generic16 | R_type | Harry_fox
  | Cross_blaim | Wonder_kid | Super_lode_runner | Majutsushi | Neo8 | Neo16 | Ram64 | Scc_cart
  | Scc_plus _ -> 0

let wizardry_sram_bit = 0x80
let ascii16_sram_bank = 0x10

(* The SRAM byte window [w] shows at [off], or -1 while it shows ROM. The
   low bits of an ASCII8 bank pick an 8KB page of the SRAM; one shorter than
   its window repeats in it. *)
let cart_sram_offset m w off =
  let size = Bytes.length m.cart_sram in
  match m.cart_mapper with
  | Ascii8_sram _ ->
    let bank = m.cart_banks.(w) in
    if bank land m.cart_sram_bit = 0 then -1
    else
      let pages = (size + 0x1fff) / 0x2000 in
      ((bank land (pages - 1)) * 0x2000) + (off land (size - 1))
  | Ascii16_sram _ ->
    if m.cart_banks.(w lsr 1) = ascii16_sram_bank then
      (((w land 1) * 0x2000) + off) land (size - 1)
    else -1
  | Plain _ | Konami | Konami_scc | Ascii8 | Ascii16 | Generic8 | Generic16 | R_type | Harry_fox
  | Cross_blaim | Wonder_kid | Super_lode_runner | Majutsushi | Neo8 | Neo16 | Ram64 | Scc_cart
  | Scc_plus _ -> -1

(* Whether a store into window [w] reaches the SRAM it shows (openMSX
   sramPages: 0x34 for Koei, 0x30 for the other ASCII8 carts). Window 1 has the
   bank registers. *)
let cart_sram_writable m w =
  match m.cart_mapper with
  | Ascii8_sram Koei -> w <> 1
  | Ascii8_sram (Ascii8_2kb | Ascii8_8kb | Wizardry) | Ascii16_sram _ -> w >= 2
  | Plain _ | Konami | Konami_scc | Ascii8 | Ascii16 | Generic8 | Generic16 | R_type | Harry_fox
  | Cross_blaim | Wonder_kid | Super_lode_runner | Majutsushi | Neo8 | Neo16 | Ram64 | Scc_cart
  | Scc_plus _ -> false

(* The SRAM byte a store to [a] reaches, or -1 *)
let cart_sram_store m a =
  let w = cart_window m a in
  if w >= 0 && cart_sram_writable m w then cart_sram_offset m w (a land 0x1fff) else -1

(* The bank R-Type keeps at 0x4000-0x7FFF *)
let r_type_fixed_bank = 0x17

(* R-Type has two ROM chips: bit 4 of a bank picks the chip. The first takes
   four bits of the bank, the second three. *)
let r_type_bank v = if v land 0x10 <> 0 then v land 0x17 else v land 0x1f

let in_cart_window a = a >= 0x4000 && a < 0xc000

(* A write to the cart's slot selects a bank. Each mapper decodes the target
   address differently; a write that hits no register is ignored (ROM is not
   RAM). Segment values are masked to the ROM size at read time. *)
let cart_bank_write m a v =
  match m.cart_mapper with
  | Plain _ | Ram64 | Scc_plus _ | Super_lode_runner (* see [mem_write] *) -> ()
  | Konami | Majutsushi ->
    (* 0x4000-0x5FFF fixed to segment 0; the upper three windows select. *)
    (match a land 0xe000 with
     | 0x6000 -> m.cart_banks.(1) <- v
     | 0x8000 -> m.cart_banks.(2) <- v
     | 0xa000 -> m.cart_banks.(3) <- v
     | _ -> ())
  | Konami_scc | Scc_cart ->
    (* Register at 0x5000/0x7000/0x9000/0xB000: (a land 0x1800) = 0x1000. *)
    if in_cart_window a && a land 0x1800 = 0x1000 then m.cart_banks.((a lsr 13) - 2) <- v
  | Ascii8 | Ascii8_sram _ ->
    (match a land 0xf800 with
     | 0x6000 -> m.cart_banks.(0) <- v
     | 0x6800 -> m.cart_banks.(1) <- v
     | 0x7000 -> m.cart_banks.(2) <- v
     | 0x7800 -> m.cart_banks.(3) <- v
     | _ -> ())
  | Ascii16 | Ascii16_sram _ ->
    (match a land 0xf800 with
     | 0x6000 -> m.cart_banks.(0) <- v
     | 0x7000 -> m.cart_banks.(1) <- v
     | _ -> ())
  | Generic8 -> if in_cart_window a then m.cart_banks.((a lsr 13) - 2) <- v
  | Generic16 -> if in_cart_window a then m.cart_banks.((a lsr 14) - 1) <- v
  | R_type -> if a land 0xc000 = 0x4000 then m.cart_banks.(1) <- r_type_bank v
  | Harry_fox ->
    (* Banks 0 and 2 go to 0x4000-0x7FFF, banks 1 and 3 to 0x8000-0xBFFF. *)
    (match a land 0xf000 with
     | 0x6000 -> m.cart_banks.(0) <- 2 * (v land 1)
     | 0x7000 -> m.cart_banks.(1) <- (2 * (v land 1)) + 1
     | _ -> ())
  | Cross_blaim -> m.cart_banks.(1) <- max 1 (v land 3)
  | Wonder_kid -> if a land 0xc000 = 0x8000 then m.cart_banks.(1) <- v
  | Neo8 ->
    (* The register of region r is decoded from A11-A13 alone (openMSX
       RomNeo8::writeMem): A11-A13 = r + 2, so 0x5000 for 0x0000, 0x5800 for
       0x2000, 0x6000 for 0x4000 ... 0x7800 for 0xA000, repeated every 0x4000. *)
    let bbb = (a lsr 11) land 7 in
    if bbb >= 2 then neo_bank_write m (bbb - 2) a v
  | Neo16 ->
    (* 16KB regions: 0x5000 for 0x0000, 0x6000 for 0x4000, 0x7000 for 0x8000
       (openMSX RomNeo16::writeMem), repeated every 0x4000. *)
    let bbb = (a lsr 11) land 7 in
    if bbb >= 2 && bbb land 1 = 0 then neo_bank_write m ((bbb lsr 1) - 1) a v

(* Guess a mapper from the ROM by looking at where its code writes bank
   registers ([ld (nn),a]). A ROM under 64KB is plain, and so is a 64KB one
   without an "AB" header at its first byte (openMSX RomFactory guessRomType).

   The decision is by *distinctive* register, not raw count: an ASCII8 game also
   writes 0x6000/0x7000 (those are two of its four registers), so a plain count
   mistakes it for ASCII16. But 0x6800/0x7800 are ASCII8's alone, 0x5000/0x9000/
   0xB000 are Konami-SCC's alone, and 0x8000/0xA000 are Konami's alone. ASCII16
   owns no unique register, so it is the fallback when 0x6000/0x7000 are written
   with none of the above. Konami is the last-resort default. The guess can be
   wrong; [load_cartridge ~mapper] overrides it.

   A plain ROM is [Mirrored Header], but a BASIC program of at most 16KB sits in
   page 2 alone: its TEXT points into 0x8000-0xBFFF, and its INIT is 0 or points
   at a RET there. *)
let basic_rom_max = 0x4000
let opcode_ret = '\xc9'

let guess_plain rom =
  let len = String.length rom in
  let word i = Char.code rom.[i] lor (Char.code rom.[i + 1] lsl 8) in
  let in_page_2 a = a land 0xc000 = 0x8000 in
  let holds_basic =
    len >= 10 && len <= basic_rom_max && rom.[0] = 'A' && rom.[1] = 'B'
    &&
    let init = word 2 and text = word 8 in
    in_page_2 text && (init = 0 || (in_page_2 init && rom.[init land (len - 1)] = opcode_ret))
  in
  if holds_basic then Pages Page2 else Mirrored Header

let guess_mapper rom =
  let len = String.length rom in
  let header_at_0 = len >= 2 && rom.[0] = 'A' && rom.[1] = 'B' in
  if len < 0x10000 || (len = 0x10000 && not header_at_0) then Plain (guess_plain rom)
  else begin
    let a8 = ref 0 and scc = ref 0 and konami = ref 0 and a16 = ref 0 in
    for i = 0 to len - 3 do
      if Char.code rom.[i] = 0x32 then begin
        let addr = Char.code rom.[i + 1] lor (Char.code rom.[i + 2] lsl 8) in
        (match addr with 0x6800 | 0x7800 -> incr a8 | _ -> ());
        (match addr with 0x5000 | 0x9000 | 0xb000 -> incr scc | _ -> ());
        (match addr with 0x8000 | 0xa000 -> incr konami | _ -> ());
        (match addr with 0x6000 | 0x7000 -> incr a16 | _ -> ())
      end
    done;
    (* ASCII8 detection returns the Koei variant: the SRAM only engages
       when a bank sets its select bit (Koei games do; plain ASCII8 never does),
       so it is a safe superset and lets Koei carts boot without an override. *)
    if !a8 > 0 && !a8 >= !scc && !a8 >= !konami then Ascii8_sram Koei
    else if !scc > 0 && !scc >= !konami then Konami_scc
    else if !konami > 0 then Konami
    else if !a16 > 0 then Ascii16
    else Konami
  end

(* ---------- FDC access log ----------

   The controller itself is [Wd2793]. Here: the last 256 window accesses
   (kind 0 read / 1 write, address 0x7FF8-0x7FFF, value, PC) for boot
   diagnosis. *)

let fdc_window_base = 0x7ff8
let fdc_log : (int * int * int * int) array = Array.make 256 (0, 0, 0, 0)
let fdc_log_i = ref 0
(* 최근 명령 PC 링(step 이 매 명령 채운다) — 계측이 앞쪽 코드에서도 읽게
   선언을 앞에 둔다. *)
let ring = Array.make 64 0
let ri = ref 0
let fdc_note m kind reg v =
  fdc_log.(!fdc_log_i land 255) <- (kind, fdc_window_base + reg, v, Z80.dump_pc m.cpu);
  incr fdc_log_i

(* The controller's clock: master ticks. An access inside an instruction
   counts from the instruction's start. *)
let fdc_time m = Z80.t_states m.cpu * Wd2793.ticks_per_cycle

(* Debug traces to stderr, off by default. The caller switches them on; the
   core never reads its environment. *)
let fdc_trace = ref false
let set_fdc_trace on = fdc_trace := on
let ppi_trace = ref false
let set_ppi_trace on = ppi_trace := on

let fdc_recent_calls () =
  Array.init (min !fdc_log_i 256) (fun k -> fdc_log.((!fdc_log_i - min !fdc_log_i 256 + k) land 255))


(* Where a plain ROM starts (openMSX RomPlain::guessLocation): each "AB"
   header at file offset 0 or 0x4000 votes, per non-zero routine pointer
   (INIT, STATEMENT, DEVICE, TEXT), for the 16KB page the pointer falls in,
   counted from that header's place in the file. 0x4000 wins ties, then
   0x0000, then 0x8000; with no vote the ROM starts at 0x0000. Returned as an
   8KB page index. *)
let plain_rom_first_page rom =
  let len = Bytes.length rom in
  let byte i = Char.code (Bytes.get rom i) in
  let votes = Array.make 3 0 in
  let header offset =
    if byte offset = Char.code 'A' && byte (offset + 1) = Char.code 'B' then
      for i = 0 to 3 do
        let addr = byte (offset + 2 + (2 * i)) + (256 * byte (offset + 3 + (2 * i))) in
        let page = (addr lsr 14) - (offset lsr 14) in
        if addr <> 0 && page >= 0 && page <= 2 then votes.(page) <- votes.(page) + 1
      done
  in
  let header_size = 0x10 in
  if len >= header_size then header 0;
  if len >= 0x4000 + header_size then header 0x4000;
  let base =
    if votes.(1) > 0 && votes.(1) >= votes.(0) && votes.(1) >= votes.(2) then 0x4000
    else if votes.(0) > 0 && votes.(0) >= votes.(2) then 0x0000
    else if votes.(2) > 0 then 0x8000
    else 0x0000
  in
  base / 0x2000

let plain_first_page rom = function
  | Header -> plain_rom_first_page rom
  | At_0000 -> 0
  | At_4000 -> 2
  | At_8000 -> 4
  | At_c000 -> 6

(* The 16KB pages of a [plain_pages], page 0 in bit 0. openMSX 22.0 has 0x0011
   for Page01, which is page 0 alone; its database has no such ROM, and here the
   name is taken at its word. *)
let pages_mask = function
  | Page0 -> 0b0001
  | Page1 -> 0b0010
  | Page01 -> 0b0011
  | Page2 -> 0b0100
  | Page12 -> 0b0110
  | Page012 -> 0b0111
  | Page3 -> 0b1000
  | Page23 -> 0b1100
  | Page123 -> 0b1110
  | Page0123 -> 0b1111

(* The 8KB bank of a plain ROM each 8KB page of the slot shows, -1 for none. A
   last bank that is not whole counts: openMSX pads it with 0xFF (Rom::addPadding),
   and here a read past the ROM's end gives that ([cart_rom_read]). A
   bank past the ROM's end is masked, as in openMSX's RomBlocks::setRom: bank
   (p - first) land (banks - 1) mirrors a power-of-two ROM over the 64KB. *)
let plain_banks layout rom =
  let banks = max 1 ((Bytes.length rom + 0x1fff) / 0x2000) in
  let wrapped bank = if bank >= 0 && bank < banks then bank else bank land (banks - 1) in
  let from start ~outside =
    let first = plain_first_page rom start in
    Array.init 8 (fun page ->
        let bank = page - first in
        if bank >= 0 && bank < banks then bank else outside bank)
  in
  match layout with
  | Mirrored start -> from start ~outside:wrapped
  | Normal start -> from start ~outside:(fun _ -> -1)
  | Pages pages ->
    let mask = pages_mask pages in
    let filled page = mask land (1 lsl (page / 2)) <> 0 in
    Array.init 8 (fun page ->
        if filled page then wrapped (List.length (List.filter filled (List.init page Fun.id))) else -1)

let set_cart m mapper rom =
  m.cart <- rom;
  m.cart_mapper <- mapper;
  m.cart_pages <-
    (match mapper with
     | Plain layout -> plain_banks layout rom
     | Konami | Konami_scc | Ascii8 | Ascii16 | Ascii8_sram _ | Ascii16_sram _ | Generic8
     | Generic16 | R_type | Harry_fox | Cross_blaim | Wonder_kid | Super_lode_runner | Majutsushi
     | Neo8 | Neo16 | Ram64 | Scc_cart | Scc_plus _ -> [||])

(* 0xFFFF 서브슬롯 레지스터의 페이지별 해석: 8비트가 4페이지 × 2비트로
   각 페이지가 볼 슬롯3 의 서브를 따로 고른다(bits0-1=page0 … bits6-7=page3).
   실기 BIOS/C-BIOS 의 RAM 검색(chkram: 0xFFFF 에 0xF0,0xE0,… 를 쓰며 순회)
   은 이 배치로 서브 조합을 만든다 — 단일 2비트로 읽으면 0x80(=page3 서브2,
   RAM)이 서브0(sub ROM)로 뭉개져 "MEMORY NOT FOUND" 가 난다(실측). *)
let slot3_sub m page = (m.slot3_sel lsr (page * 2)) land 3

(* The RAM mapper, as openMSX MSXMemoryMapperBase has it. A register keeps
   the bits that can name a segment, bit_ceil(segments) - 1, and reads back
   with the bits above set: a 512KB mapper reads segment 3 as 0xE3. A
   register past the last segment (only when the count is not a power of
   two) folds with segments - 1. *)
let ram_segments m = Bytes.length m.ram / 0x4000

let mapper_mask m =
  let n = ram_segments m in
  let rec ceil p = if p >= n then p else ceil (p * 2) in
  ceil 1 - 1

let ram_offset m page off =
  let n = ram_segments m in
  let seg = m.mapper.(page) in
  (if seg < n then seg else seg land (n - 1)) * 0x4000 + off

(* The SCC weights in 1/63 PSG level units per SCC level unit: openMSX gives
   the SCC an amplification of 1/128 (SCC.cc) against the PSG's 1.0 at
   volume 21000 (C-BIOS_MSX2+.xml), a PSG channel at volume 15 is 4096 here,
   and the volume is the cartridge's: 9000 for a ROM cartridge
   (HardwareConfig::createRomConfig), 11500 for the empty SCC cartridge
   (extensions/scc.xml), 13000 for the SCC+ cartridges
   (extensions/Konami_Snatcher_Sound_Cartridge.xml). 4096 x 63 x V / 128 /
   21000 = 0.096 V. *)
let scc_weight_rom = 864
let scc_weight_empty_cart = 1104
let scc_weight_plus = 1248

let scc_weight = function
  | Konami_scc -> Some scc_weight_rom
  | Scc_cart -> Some scc_weight_empty_cart
  | Scc_plus _ -> Some scc_weight_plus
  | Plain _ | Konami | Ascii8 | Ascii16 | Ascii8_sram _ | Ascii16_sram _ | Generic8 | Generic16
  | R_type | Harry_fox | Cross_blaim | Wonder_kid | Super_lode_runner | Majutsushi | Neo8 | Neo16
  | Ram64 -> None

(* The T-state of a memory access: the instruction's first. The Z80 core
   gives memory callbacks no cycle within the instruction, so an SCC access
   lands up to an instruction's length early. *)
let mem_cycle m = Z80.t_states m.cpu

(* A Konami SCC mapper opens its SCC at 0x9800-0x9FFF while bank 3's
   register, written at 0x9000-0x97FF, has its low six bits set
   (RomKonamiSCC::writeMem: the same write sets both). *)
let konami_scc_window m a =
  a >= 0x9800 && a < 0xa000 && m.cart_banks.(2) land 0x3f = 0x3f

(* The sound observer mixes up to [at] before the SCC's registers change. *)
let scc_changes m ~at =
  match m.audio with None -> () | Some a -> Msx_audio.scc_write a ~at

(* What slot 2 reads when its cart has an SCC, or -1 to leave the read to
   the MegaROM path. *)
let scc_cart_read m a =
  match m.cart_mapper with
  | Konami_scc -> if konami_scc_window m a then Scc.read m.scc ~at:(mem_cycle m) a else -1
  | Scc_cart -> if konami_scc_window m a then Scc.read m.scc ~at:(mem_cycle m) a else 0xff
  | Scc_plus kind ->
    Scc_plus.read kind ~ram:m.cart ~banks:m.cart_banks ~mode:m.scc_plus_mode m.scc
      ~at:(mem_cycle m) a
  | Plain _ | Konami | Ascii8 | Ascii16 | Ascii8_sram _ | Ascii16_sram _ | Generic8 | Generic16
  | R_type | Harry_fox | Cross_blaim | Wonder_kid | Super_lode_runner | Majutsushi | Neo8 | Neo16
  | Ram64 -> -1

(* The DAC's sample of a byte: 0x80 is silence (openMSX DACSound8U). *)
let dac_silence = 0x80

let set_cart_dac m ~at level =
  m.cart_dac <- level;
  match m.audio with None -> () | Some a -> Msx_audio.dac_write a ~at level

(* A write the sound part of slot 2's cart takes; false leaves it to the bank
   registers. RomKonamiSCC ignores writes below 0x5000 and from 0xC000; the SCC
   window comes before the bank registers. *)
let cart_sound_write m a v =
  match m.cart_mapper with
  | Majutsushi ->
    let taken = a land 0xf000 = 0x5000 in
    if taken then set_cart_dac m ~at:(mem_cycle m) ((v land 0xff) - dac_silence);
    taken
  | Konami_scc | Scc_cart ->
    if konami_scc_window m a then begin
      let at = mem_cycle m in
      scc_changes m ~at;
      Scc.write m.scc ~at a v;
      true
    end
    else false
  | Scc_plus kind ->
    let at = mem_cycle m in
    scc_changes m ~at;
    m.scc_plus_mode <-
      Scc_plus.write kind ~ram:m.cart ~banks:m.cart_banks ~mode:m.scc_plus_mode m.scc ~at a v;
    true
  | Plain _ | Konami | Ascii8 | Ascii16 | Ascii8_sram _ | Ascii16_sram _ | Generic8 | Generic16
  | R_type | Harry_fox | Cross_blaim | Wonder_kid | Super_lode_runner | Neo8 | Neo16 | Ram64 -> false

(* An FM-PAC YM2413 data write (0x7FF5, or port 0x7D while enabled): the
   register the latch names, when it names one, takes [v] after the mix has
   caught up to [at]. *)
let fmpac_data m f ~at v =
  let latch = Fmpac.latch f in
  if latch < Ym2413.registers then begin
    let r = Ym2413.canonical latch in
    (match m.audio with None -> () | Some a -> Msx_audio.fmpac_write a ~at r v);
    Fmpac.set_register f r v
  end

(* A PAC or an FM-PAC answers in page 1 only; the MSX-AUDIO BIOS in all
   four pages. *)
let slot1_read m page a =
  match m.slot1 with
  | Empty_slot1 -> 0xff
  | Pac_slot1 p -> if page = 1 then Pac.read p a else 0xff
  | Fmpac_slot1 f -> if page = 1 then Fmpac.read f a else 0xff
  | Msx_audio_slot1 b -> Msx_audio_bios.read b a

let slot1_write m page a v =
  match m.slot1 with
  | Empty_slot1 -> ()
  | Pac_slot1 p -> if page = 1 then Pac.write p a v
  | Fmpac_slot1 f ->
    if page = 1 then
      if Fmpac.is_data a then fmpac_data m f ~at:(mem_cycle m) v else Fmpac.write f a v
  | Msx_audio_slot1 b -> Msx_audio_bios.write b a v

let disk_rom_size = 0x4000
let disk_init_entry = 0x4100 (* the "AB" INIT vector; C-BIOS CALLSLTs here *)

(* The stub interface ROM: "AB" and the INIT vector, every other byte a
   RET. The traps serve its entries before their RETs run. *)
let hle_interface_rom =
  let rom = Bytes.make disk_rom_size '\xc9' in
  Bytes.set rom 0 'A';
  Bytes.set rom 1 'B';
  Bytes.set rom 2 (Char.chr (disk_init_entry land 0xff));
  Bytes.set rom 3 (Char.chr ((disk_init_entry lsr 8) land 0xff));
  rom

(* The interface ROM page 1 of slot 3-3 shows while a disk is loaded. *)
let interface_rom m =
  if Bytes.length m.disk = 0 then None
  else
    match m.disk_interface with
    | No_interface -> None
    | Hle_interface -> Some hle_interface_rom
    | Real_interface rom -> Some rom
    | Cart_interface -> if Bytes.length m.cart >= disk_rom_size then Some m.cart else None

let real_interface m =
  match m.disk_interface with
  | Real_interface _ -> true
  | No_interface | Hle_interface | Cart_interface -> false

(* Whether the WD2793 window 0x3FF8-0x3FFF of [page] shows through [slot]:
   in 3-3, the interface's own slot, while its ROM shows; for a restored
   format 12 or older state also in slot 2, the buffer its ROM rides in. *)
let fdc_window m ~slot ~page =
  match interface_rom m with
  | None -> false
  | Some _ -> (
    let in_33 = slot = 3 && slot3_sub m page = 3 in
    match m.disk_interface with
    | Cart_interface -> in_33 || slot = 2
    | No_interface | Hle_interface | Real_interface _ -> in_33)

let mem_read m addr =
  let a = addr land 0xffff in
  let page = a lsr 14 in
  let slot =
    match page with
    | 0 -> m.ppi_a land 3
    | 1 -> (m.ppi_a lsr 2) land 3
    | 2 -> (m.ppi_a lsr 4) land 3
    | _ -> (m.ppi_a lsr 6) land 3
  in
  let scc = if slot = 2 then scc_cart_read m a else -1 in
  if a = 0xffff && slot = 3 then lnot m.slot3_sel land 0xff
  else if slot = 1 then slot1_read m page a
  else if slot = 2 && m.cart_mapper = Ram64 then Char.code (Bytes.get m.cart a)
  else if scc >= 0 then scc
  else if a land 0x3ff8 = 0x3ff8 && fdc_window m ~slot ~page then
    (* NMS8250 의 WD2793 은 I/O 포트가 아니라 메모리 매핑: 인터페이스 슬롯의
       페이지마다 0x3FF8-0x3FFF 창(=0x7FF8-0x7FFF 미러)에 상태/트랙/섹터/데이터
       레지스터가 보인다(openMSX 설정 문서: "FDC registers are visible in all
       4 pages"). 실 디스크 ROM(0x782B 폴링 루프)은 이 창으로만 칩을 다룬다.
       +0..3 = 상태·명령/트랙/섹터/데이터, +4 = 사이드, +5 = 드라이브·모터와
       디스크 교체, +7 = DRQ·INTRQ (배치는 Wd2793.read). 어느 슬롯에서
       보이는지는 [fdc_window] 가 정한다. *)
    begin
      let r = a land 7 in
      let v = Wd2793.read m.fdc ~disk:m.disk ~time:(fdc_time m) r in
      fdc_note m 0 r v;
      v
    end
  else
    let w = if slot = 2 && Bytes.length m.cart > 0 then cart_window m a else -1 in
    if w >= 0 then begin
      (* MegaROM: each 8KB window shows the segment its bank register selects
         ([cart_window] says which window an address falls in). The cart sits in
         slot 2 (see load_cartridge). *)
      let off = cart_sram_offset m w (a land 0x1fff) in
      if off >= 0 then Char.code (Bytes.get m.cart_sram off) else cart_rom_read m w (a land 0x1fff)
    end
    else
  begin
    let off = a land 0x3fff in
    match slot with
    | 0 | 1 | 2 ->
      let rom, roff =
        match slot, page with
        | 0, 0 | 0, 1 ->
          (* 32KB 메인 ROM: 페이지0 = 앞 16KB, 페이지1 = 뒤 16KB. 페이지
             상대 오프셋만 쓰면 앞半이 양쪽에 미러로 보인다 — 실기 BIOS 의
             페이지1 코드(예: 0x7BD2 의 VDP PAL 설정)가 문자열 영역으로
             보여 부트가 "FILE" 을 실행하며 RST0 루프에 빠진다(실측). *)
          (m.main_rom, if page = 1 && Bytes.length m.main_rom >= 0x8000
                        then 0x4000 + off else off)
        | 1, 0 | 1, 1 | 1, 2 ->
          (* 실기 NMS8250 의 슬롯1 은 미장착 카트리지 슬롯 — 전 페이지가 빈
             버스(0xFF) 다. main ROM 미러를 보이면(실측: page0[0]=0xF3) 실
             BIOS 의 슬롯 스캔(page0 헤더 읽기)이 슬롯1 을 "뭔가 있는 슬롯"으로
             오인한다. 슬롯2 의 page0 폴백(main ROM) 과는 다르다 — 그쪽은 카트
             없는 C-BIOS 부트가 쓰는 경로다. *)
          (Bytes.make 0 '\000', 0)
        | 2, _ when Bytes.length m.cart = 0 && real_interface m ->
          (* 실ROM 부트(실기 BIOS)에서 빈 카트리지 슬롯은 실기처럼 전 페이지 빈
             버스다. 아래 main ROM 폴백은 C-BIOS 부트의 것이라, 실 BIOS 의 슬롯
             스캔이 슬롯 2 를 "뭔가 있는 슬롯"으로 오인하게 만든다. *)
          (Bytes.make 0 '\000', 0)
        | 2, _ when Bytes.length m.cart > 0 ->
          (* Where the cart shows nothing ([cart_window]) the bus is empty. *)
          (Bytes.make 0 '\000', 0)
        | 2, 0 | 2, 1 ->
          (* 카트가 없는 C-BIOS 부트의 기존 폴백(main ROM 미러) — 그 부트가
             이 뷰를 읽는다. *)
          (m.main_rom, off)
        | 2, 2 -> (m.logo_rom, off)
        | 0, 3 | 1, 3 | 2, 3 ->
          (* 실기 NMS8250: 슬롯0-2 의 page3(0xC000-) 는 빈 버스(0xFF) 다.
             main ROM(32KB) 이 page0-1 까지라 page3 에서 그 마지막 바이트를
             미러로 보이면, BIOS 의 서브슬롯 판정 루틴(0x7B8D-0x7BB2: ppi 를
             0x00/0x40/0x80/0xC0 로 돌려 page3 를 슬롯0-3 으로 맞추고 0xFFFF
             를 읽어 CPL 한 값을 fcc5-8 에 기록)이 "슬롯0 page3 unmapped" 판정
             을 ROM 미러값으로 오염시킨다 — 실측 fcc5=0xE7 = CPL(main ROM
             0x3FFF=0x18), 실기는 CPL(0xFF)=0x00. 이 테이블을 훑는 카트 스캔
             순회가 스킵돼 디스크 부트 대신 BASIC 폴백한다. *)
          (Bytes.make 0 '\000', 0)
        | _ -> (m.logo_rom, off)
      in
      if Bytes.length rom = 0 then 0xff
      else Char.code (Bytes.get rom (min roff (Bytes.length rom - 1)))
    | _ ->
      (* 슬롯3 의 2차 배치는 openMSX 정본 Philips_NMS_8250 과 같다:
         3-0 = sub ROM(16KB 가 슬롯 전 페이지에 미러 — "mirrored all over
         the slot"), 3-1 = 빈 버스, 3-2 = RAM 매퍼(128KB), 3-3 = WD2793 디스크
         인터페이스(ROM 은 page1 에만 보이고 FDC 레지스터 창은 전 페이지).
         이전 배치(3-0=RAM, 3-1=sub, 3-2=cart)는 워밍업 재생을 위해 섞은
         것이라 실 BIOS 의 RAM 검색(0x7D5D: 0xEF00 쓰고 되읽기)이 서브3 의
         page2·3 을 RAM 으로 오인, EXPTBL(fcc8) 오염으로 이어졌다(실측).
         MSX-MUSIC 이 있으면 그 ROM 이 3-1 의 page 1 에 보인다 — openMSX
         C-BIOS_MSX2+.xml 이 MSX-MUSIC 을 둔 자리(secondary slot 1, mem base
         0x4000 size 0x4000)다. 나머지 page 는 빈 버스다. *)
      match slot3_sub m page with
      | 0 -> Char.code (Bytes.get m.sub_rom (off land 0x3fff))
      | 1 ->
        let size = Bytes.length m.music_rom in
        if page = 1 && m.msx_music && size > 0 then
          (* A ROM smaller than the page repeats over it (openMSX
             MSXMusicBase reads rom[address & (size - 1)]). *)
          Char.code (Bytes.get m.music_rom (off land (size - 1)))
        else 0xff
      | 2 ->
        Char.code (Bytes.get m.ram (ram_offset m page off))
      | _ -> (
        match interface_rom m with
        | Some rom when page = 1 -> Char.code (Bytes.get rom (min off (Bytes.length rom - 1)))
        | Some _ | None -> 0xff)
  end

let mem_write m addr v =
  let a = addr land 0xffff in
  let page = a lsr 14 in
  let slot =
    match page with
    | 0 -> m.ppi_a land 3
    | 1 -> (m.ppi_a lsr 2) land 3
    | 2 -> (m.ppi_a lsr 4) land 3
    | _ -> (m.ppi_a lsr 6) land 3
  in
  (* Super Lode Runner takes its bank from a write to 0x0000 in any slot
     (openMSX RomSuperLodeRunner::globalWrite). *)
  if a = 0 && m.cart_mapper = Super_lode_runner then m.cart_banks.(1) <- v land 0xff;
  if a = 0xffff && slot = 3 then m.slot3_sel <- v land 0xff
  else if slot = 1 then slot1_write m page a v
  else if slot = 2 && m.cart_mapper = Ram64 then Bytes.set m.cart a (Char.chr (v land 0xff))
  else if slot = 2 && cart_sound_write m a v then ()
  else if a land 0x3ff8 = 0x3ff8 && fdc_window m ~slot ~page then
    (* 메모리 매핑 FDC 창의 쓰기 면(읽기 면의 주석 참조): +0..3 = 명령/
       트랙/섹터/데이터, +4 = 사이드(bit0), +5 = 드라이브(bits0-1)·모터(bit7)
       (openMSX PhilipsFDC, 배치는 Wd2793.write). *)
    begin
      (if !fdc_trace then begin
         Printf.eprintf "fdcwin W %04x=%02x @%04x sp=%04x ppi=%02x sl3=%02x\n  ring:"
           a (v land 0xff) (Z80.dump_pc m.cpu) (Z80.dump_sp m.cpu)
           m.ppi_a m.slot3_sel;
         (* 직전 명령 64스텝(링 전체) — KEYINT 주기를 넘어 그 사이 실행까지. *)
         for k = max 0 (!ri - 64) to !ri - 1 do
           Printf.eprintf " %04x" ring.(k land 63)
         done;
         Printf.eprintf "\n%!"
       end);
      fdc_note m 1 (a land 7) (v land 0xff);
      Wd2793.write m.fdc ~disk:m.disk ~time:(fdc_time m) (a land 7) v
    end
  else if slot = 2 then begin
    let off = cart_sram_store m a in
    if off >= 0 then Bytes.set m.cart_sram off (Char.chr (v land 0xff))
    else
      (* Otherwise a write to the cart is a bank select, not a store. *)
      cart_bank_write m a (v land 0xff)
  end
  else if slot = 3 && slot3_sub m page = 2 then begin
    (* 슬롯3 의 쓰기 면은 정본 배치에서 서브2(RAM 매퍼)뿐 — sub ROM(서브0)
       과 디스크 인터페이스(서브3)는 ROM/버스라 쓰기가 무시된다. *)
    Bytes.set m.ram (ram_offset m page (a land 0x3fff)) (Char.chr (v land 0xff))
  end

(* PSG R#14 = 조이스틱 포트 입력. R#15 bit6 이 포트 선택(0 = 1번), 2번 포트는
   비어 있다. bit6 = 키배열 점퍼(50on = 0), bit7 = 카세트 입력(아래).
   정본: openMSX MSXPSG::readA, DummyJoystick::read = 0x3F. openMSX 21
   C-BIOS_MSX2 실측: 테이프 없이 두 포트 모두 0xBF. *)
let joystick_idle = 0x3f

(* i8255 control word bits (openMSX I8255.cc). Bit 7 set: a mode word.
   Bit 7 clear: bits 3-1 pick a port C bit and bit 0 sets or clears it. *)
let ppi_set_mode = 0x80
let ppi_mode_a = 0x60
let ppi_mode_b = 0x04
let ppi_input_a = 0x10
let ppi_input_b = 0x02
let ppi_input_c_high = 0x08
let ppi_input_c_low = 0x01

(* The mode every MSX BIOS sets: port A and C outputs, port B the keyboard
   input. [create] starts the PPI in it. A real i8255 resets with every
   port an input (openMSX I8255::reset), but C-BIOS and the NMS 8250 BIOS
   both write 0x82 to port 0xAB before any other PPI access (openMSX 21.0:
   at 6.7 us and 31 us), so a BIOS boot cannot tell the two apart. The
   tests that drive the ports with no BIOS rely on starting here. *)
let ppi_bios_mode = ppi_set_mode lor ppi_input_b

let ppi_is_input m bit = m.ppi_ctrl land bit <> 0

(* Port C high drives its pins only while it is an output
   (I8255::outputPortC), after a latch write, a bit set or reset, or a
   mode word. *)
let ppi_drive_c_high m =
  if not (ppi_is_input m ppi_input_c_high) then m.ppi_c_high <- m.ppi_c lsr 4

(* A mode word re-drives the output ports from their latches
   (I8255::writeControlPort). The pins of a port that turns into an input
   keep the value they had. *)
let ppi_write_control m v =
  if v land ppi_set_mode <> 0 then begin
    let latch_a = if ppi_is_input m ppi_input_a then m.ppi_latch_a else m.ppi_a in
    if not (ppi_is_input m ppi_input_c_low) then m.ppi_row <- m.ppi_c land 0x0f;
    m.ppi_ctrl <- v;
    if ppi_is_input m ppi_input_a then m.ppi_latch_a <- latch_a else m.ppi_a <- latch_a
  end else begin
    let bit = 1 lsl ((v lsr 1) land 7) in
    m.ppi_c <- if v land 1 <> 0 then m.ppi_c lor bit else m.ppi_c land lnot bit
  end;
  ppi_drive_c_high m

(* The keyboard row the port C low pins select: the latch while that half
   is an output, the value it last drove while it is an input. *)
let ppi_selected_row m =
  if ppi_is_input m ppi_input_c_low then m.ppi_row else m.ppi_c land 0x0f

(* Port C bit 4 low runs the cassette motor (openMSX MSXPPI::writeC1). It
   follows the pins, so the motor stays off until the BIOS first drives
   port C high: on the NMS 8250, its mode word at cycle 112. *)
let cassette_motor_bit = 0x1 (* of the port C high nibble *)
let cassette_motor m = m.ppi_c_high land cassette_motor_bit = 0
let cassette_input_bit = 0x80

(* Port C bit 7 is the key click, a 1-bit sound source the MSX mixes with
   the PSG (The MSX Red Book, ch. 1: "attenuated and mixed with the audio
   output from the Programmable Sound Generator"; MSX2 Technical Handbook,
   fig. 5.10). It follows the pins, as the motor does. Bit 5, the cassette
   write signal, is not a sound source: it is "filtered and attenuated
   before being taken to the cassette DIN socket as the MIC signal" (same
   chapter), and openMSX MSXPPI::writeC1 hands it to the cassette port
   alone.
   At power-on the pins hold ones until the BIOS first drives port C
   (C-BIOS: at 6.7 us), so the click starts high. openMSX starts its click
   low and moves it only on an edge of the bit; the two agree from the
   first time the bit is low. *)
let key_click_bit = 0x8 (* of the port C high nibble *)
let key_click m = m.ppi_c_high land key_click_bit <> 0

(* The tape moves up to a port C write with the motor as it was. *)
(* A match, not Option.iter: a closure here would allocate on every port C
   write, and port C is the key click's sound source. *)
let cassette_advance m =
  match m.cassette with
  | None -> ()
  | Some d -> Cassette.advance d ~cycle:(Z80.t_states m.cpu) ~motor:(cassette_motor m)

(* With no tape the input reads 1: openMSX's comparator takes a sample >= 0
   as high, and an empty deck gives silence (0). *)
let cassette_input m =
  match m.cassette with
  | None -> true
  | Some d -> Cassette.input d ~cycle:(Z80.t_states m.cpu) ~motor:(cassette_motor m)

let psg_read m =
  match m.psg_latch with
  | 14 ->
    let joystick = if m.psg.(15) land 0x40 = 0 then m.joy1 else joystick_idle in
    (joystick land lnot cassette_input_bit)
    lor (if cassette_input m then cassette_input_bit else 0)
  | r when r < 16 -> m.psg.(r)
  | _ -> 0xff

let keyboard_row m row =
  if row >= key_rows then 0xff
  else begin
    let bits = ref 0xff in
    for b = 0 to 7 do
      if m.keys.((row * 8) + b) then bits := !bits land lnot (1 lsl b)
    done;
    !bits
  end

(* The RP5C01 drives only the low four data lines, so a read of port 0xB5
   shows the register in the low nibble and 1s above it (openMSX
   MSXRTC::readIO ORs 0xF0). Port 0xB4 is write-only: the machine maps only
   0xB5 for input, so a read of 0xB4 finds no device and gets 0xFF. *)
let rtc_data_high = 0xf0

(* The printer port as the NMS 8250's S-3527 has it (openMSX MSXPrinterPort
   with Philips_NMS_8250.xml): 0x90-0x97 all read the status, the unused
   bits read 0 (measured on an NMS 8250), and bit 1 is BUSY. No printer is
   plugged, so BUSY stays high: not ready. *)
let printer_not_ready = 0x02

(* The Y8950 a port of 0xC0-0xC3 reaches, if any. Without the MSX-AUDIO
   BIOS it answers at 0xC0 (status, latch) and 0xC1 (data), as openMSX's
   "audio" extension. With the BIOS in slot 1 each pair answers only while
   0x7FFF turns it on, 0xC2/0xC3 like 0xC0/0xC1 (openMSX
   PanasonicAudioPeriphery::setIOPorts). *)
let msx_audio_port m port =
  match m.y8950 with
  | None -> None
  | Some y ->
    let pair_c0 = port land 0xfe = 0xc0 in
    let on =
      match m.slot1 with
      | Msx_audio_slot1 b -> if pair_c0 then Msx_audio_bios.c0_ports b else Msx_audio_bios.c2_ports b
      | Empty_slot1 | Pac_slot1 _ | Fmpac_slot1 _ -> pair_c0
    in
    if on then Some y else None

let msx_audio_read m ~at port =
  match msx_audio_port m port with
  | None -> 0xff
  | Some y ->
    let at = Z80.t_states m.cpu + at in
    if port land 1 = 0 then Y8950.read_status y ~at else Y8950.read_data y ~at

(* A Moonsound's FM part at 0xC4-0xC7: the even ports read the status,
   the odd ones the selected register (openMSX YMF278B::readIO). *)
let moonsound_read m ~at port =
  match m.moonsound with
  | None -> 0xff
  | Some s -> if port land 1 = 0 then Moonsound.read_status s ~at:(Z80.t_states m.cpu + at) else Moonsound.read_data s

(* Its wave part at 0x7E/0x7F: 0x7E reads FFh ("read latch, not
   supported"), 0x7F the selected register. A read of R#6 moves the
   memory address, in the sound's copy too. *)
let moonsound_wave_port_read m ~at port =
  match m.moonsound with
  | None -> 0xff
  | Some _ when port land 1 = 0 -> 0xff
  | Some s ->
    Option.iter (fun a -> Msx_audio.moonsound_wave_read a (Moonsound.wave_latch s)) m.audio;
    Moonsound.wave_read s ~at:(Z80.t_states m.cpu + at)

let port_read m ~at port =
  match port land 0xff with
  | 0x90 | 0x91 | 0x92 | 0x93 | 0x94 | 0x95 | 0x96 | 0x97 -> printer_not_ready
  | 0xB5 -> Rtc.read m.rtc ~cycle:(Z80.t_states m.cpu) m.rtc_reg lor rtc_data_high
  | 0x98 -> Vdp.io_read m.vdp ~port:0x98
  | 0x99 -> Vdp.io_read m.vdp ~port:0x99
  (* openMSX I8255::readPortA/B: mode 1 and 2 read 0xFF, an output port
     reads its latch, an input reads the device. MSXPPI::peekA is 0; port B
     is the keyboard row (pressed = 0). *)
  | 0xA8 ->
    if m.ppi_ctrl land ppi_mode_a <> 0 then 0xff
    else if ppi_is_input m ppi_input_a then 0
    else m.ppi_a
  | 0xA9 ->
    if m.ppi_ctrl land ppi_mode_b <> 0 then 0xff
    else if ppi_is_input m ppi_input_b then keyboard_row m (ppi_selected_row m)
    else m.ppi_b
  (* readPortC: each input half reads 0xF (MSXPPI::peekC0/C1). *)
  | 0xAA ->
    (if ppi_is_input m ppi_input_c_high then 0xf0 else m.ppi_c land 0xf0)
    lor (if ppi_is_input m ppi_input_c_low then 0x0f else m.ppi_c land 0x0f)
  | 0xAB -> m.ppi_ctrl
  | 0xFC | 0xFD | 0xFE | 0xFF ->
    m.mapper.(port land 3) lor (lnot (mapper_mask m) land 0xff)
  | 0xA2 -> psg_read m
  | 0xC0 | 0xC1 | 0xC2 | 0xC3 -> msx_audio_read m ~at port
  | 0xC4 | 0xC5 | 0xC6 | 0xC7 -> moonsound_read m ~at port
  | 0x7E | 0x7F -> moonsound_wave_port_read m ~at port
  | _ -> 0xff

(* The T-state of a port access [at] cycles into the instruction in
   progress. *)
let access_cycle m ~at = Z80.t_states m.cpu + at

(* The key click takes the port C bit 7 pin's level from a port write on. *)
let key_click_follows m ~at =
  match m.audio with
  | None -> ()
  | Some a -> Msx_audio.click_write a ~at:(access_cycle m ~at) (key_click m)

let port_write m ~at port v =
  let ppi_trace = !ppi_trace in
  (if ppi_trace && (port land 0xff) = 0xA8 then
     Printf.eprintf "a8 %02x @%04x iff=%b hl=%04x ret=%04x sl3=%02x m=%d,%d,%d,%d\n%!"
       (v land 0xff) (Z80.dump_pc m.cpu) (Z80.dump_iff1 m.cpu) (Z80.dump_hl m.cpu)
       (mem_read m (Z80.dump_sp m.cpu) lor (mem_read m ((Z80.dump_sp m.cpu) + 1) lsl 8))
       m.slot3_sel m.mapper.(0) m.mapper.(1) m.mapper.(2) m.mapper.(3));
  (if ppi_trace && (port land 0xff) >= 0xFC then
     Printf.eprintf "map p%d=%02x @%04x\n%!" (port land 3) (v land 0x3f)
       (Z80.dump_pc m.cpu));
  match port land 0xff with
  | 0x2E | 0x2F ->
    (* 게임 커널의 디버그 채널(룬마스터 TPA 0x09B8 의 문자열 출력 루틴이
       0x2F 로 글자를 뱉는다) — 관측용으로 흘린다. *)
    Printf.eprintf "%c" (Char.chr (v land 0xff));
    if v = 0x0d then Printf.eprintf "\n%!"
  | 0x98 | 0x99 | 0x9A | 0x9B -> Vdp.io_write m.vdp ~port:(port land 0xff) v
  | 0xA8 ->
    if ppi_is_input m ppi_input_a then m.ppi_latch_a <- v land 0xff
    else m.ppi_a <- v land 0xff
  | 0xA9 -> m.ppi_b <- v land 0xff
  (* Port C bit 4 runs the cassette motor; both ports can change it. *)
  | 0xAA ->
    cassette_advance m;
    m.ppi_c <- v land 0xff;
    ppi_drive_c_high m;
    key_click_follows m ~at
  | 0xAB ->
    cassette_advance m;
    ppi_write_control m (v land 0xff);
    key_click_follows m ~at
  | 0xA0 -> m.psg_latch <- v land 0xff
  | 0xA1 ->
    if m.psg_latch < 16 then begin
      (match m.audio with
       | None -> ()
       | Some a -> Msx_audio.psg_write a ~at:(access_cycle m ~at) m.psg_latch v);
      m.psg.(m.psg_latch) <- v land 0xff
    end
  (* MSX-MUSIC's ports, and an FM-PAC's while 0x7FF6 bit 0 lets them reach
     it: two chips, each with its own latch, as openMSX has them. Without
     either, nothing listens there. *)
  | 0x7C ->
    if m.msx_music then m.opll_latch <- v land 0xff;
    (match m.slot1 with
     | Fmpac_slot1 f when Fmpac.ports_enabled f -> Fmpac.set_latch f v
     | Fmpac_slot1 _ | Pac_slot1 _ | Empty_slot1 | Msx_audio_slot1 _ -> ())
  | 0x7D ->
    if m.msx_music && m.opll_latch < Ym2413.registers then begin
      let r = Ym2413.canonical m.opll_latch in
      (match m.audio with
       | None -> ()
       | Some a -> Msx_audio.opll_write a ~at:(access_cycle m ~at) r v);
      m.opll.(r) <- v land 0xff
    end;
    (match m.slot1 with
     | Fmpac_slot1 f when Fmpac.ports_enabled f -> fmpac_data m f ~at:(access_cycle m ~at) v
     | Fmpac_slot1 _ | Pac_slot1 _ | Empty_slot1 | Msx_audio_slot1 _ -> ())
  | 0xC0 | 0xC2 -> (match msx_audio_port m port with Some y -> Y8950.write_address y v | None -> ())
  | 0xC1 | 0xC3 -> (
    match msx_audio_port m port with
    | None -> ()
    | Some y ->
      let at = access_cycle m ~at in
      (match m.audio with
       | None -> ()
       | Some a -> Msx_audio.y8950_write a ~at (Y8950.latch y) v);
      Y8950.write_data y ~at v)
  | 0xC4 | 0xC6 -> (
    match m.moonsound with
    | Some s -> Moonsound.write_address s ~at:(access_cycle m ~at) ~second:(port land 0xff = 0xC6) v
    | None -> ())
  | 0xC5 | 0xC7 -> (
    match m.moonsound with
    | None -> ()
    | Some s ->
      let at = access_cycle m ~at in
      (match m.audio with
       | None -> ()
       | Some a -> Msx_audio.moonsound_write a ~at (Moonsound.data_register s) v);
      Moonsound.write_data s ~at v)
  | 0x7E -> Option.iter (fun s -> Moonsound.wave_select s ~at:(access_cycle m ~at) v) m.moonsound
  | 0x7F -> (
    match m.moonsound with
    | Some s when Moonsound.new2 s ->
      let at = access_cycle m ~at in
      Option.iter (fun a -> Msx_audio.moonsound_wave_write a ~at (Moonsound.wave_latch s) v) m.audio;
      Moonsound.wave_write s ~at v
    | Some _ | None -> ())
  | 0xFC | 0xFD | 0xFE | 0xFF ->
    mapper_writes.(port land 3) <- mapper_writes.(port land 3) + 1;
    m.mapper.(port land 3) <- v land mapper_mask m
  | 0xB4 -> m.rtc_reg <- v land 0xff
  | 0xB5 -> Rtc.write m.rtc ~cycle:(Z80.t_states m.cpu) m.rtc_reg v
  | _ -> ()

(* 메모리 쓰기 감시 — write 클로저가 참조하므로 create 보다 앞에. *)
let watch_mem_on = ref false
let watch_mem_addrs : int list ref = ref []
let watch_mem_log : (int * int * int * int) list ref = ref []
let instr_count = ref 0

(* Run the VDP to cycle [at] of the instruction in progress, so a port
   access sees the VDP as it is at that cycle (issue #76). *)
let vdp_catch_up m ~at =
  if at > m.vdp_ahead then begin
    Vdp.advance m.vdp ~cycles:(at - m.vdp_ahead);
    m.vdp_ahead <- at
  end

(* Every RAM byte reads 0xFF at power-on. openMSX Ram::clear fills RAM with
   0xFF unless the machine config gives an initialContent pattern, and the
   C-BIOS machines give none. Eggerland Mystery 2 reads 0xED21 before it
   writes it and takes another path when the byte is 0x00. Rune Master 1's
   disk boot ends the same with 0xFF as with the Philips NMS 8250 tile
   (00 FF)*128 (FF 00)*128 we filled before, and differently with zeros. *)
let ram_power_on_byte = '\xff'

(* The MSX-MUSIC ROM sits in one 16KB page; a smaller one repeats over it,
   which needs a power of two (openMSX MSXMusicBase refuses other sizes). *)
let music_rom_max = 0x4000

let music_rom_of_string ~msx_music rom =
  let size = String.length rom in
  if size = 0 then Bytes.empty
  else if not msx_music then
    invalid_arg "Msx.create: a machine without MSX-MUSIC takes no MSX-MUSIC ROM"
  else if size > music_rom_max || size land (size - 1) <> 0 then
    invalid_arg "Msx.create: the MSX-MUSIC ROM must be a power of two up to 16KB"
  else Bytes.of_string rom

let create_with ~msx_music ~machine =
  let main = match machine.roms with x :: _ -> x | [] -> "" in
  let logo = match machine.roms with _ :: x :: _ -> x | _ -> "" in
  let sub = match machine.roms with _ :: _ :: x :: _ -> x | _ -> "" in
  let music = match machine.roms with _ :: _ :: _ :: x :: _ -> x | _ -> "" in
  let music_rom = music_rom_of_string ~msx_music music in
  let ram_kb = max 64 machine.ram_kb in
  let m_ref : t option ref = ref None in
  (* No memory-mapped device here keeps time, so the access cycle is not
     needed yet. *)
  let read ~at:_ a = match !m_ref with Some m -> mem_read m a | None -> 0xff in
  let write ~at:_ a v =
    match !m_ref with
    | Some m ->
      mem_write m a v;
      (* 감시 주소 쓰기 기록 — 명령 경계가 아니라 폴링된 사이클 중이라
         PC 는 근접 위치다. *)
      if !watch_mem_on && List.mem a !watch_mem_addrs then
        watch_mem_log :=
          (!instr_count, a, v land 0xff, Z80.dump_pc m.cpu) :: !watch_mem_log
    | None -> () in
  let pin ~at p =
    match !m_ref with Some m -> vdp_catch_up m ~at; port_read m ~at p | None -> 0xff
  in
  let pout ~at p v =
    match !m_ref with Some m -> vdp_catch_up m ~at; port_write m ~at p v | None -> ()
  in
  let m =
    {
      cpu =
        (* MSX 는 M1 마다 대기 1 사이클을 넣는다 (openMSX Z80.hh
           WAIT_CYCLES = 1). 없으면 CPU 가 실기보다 빨리 돈다. *)
        Z80.create ~m1_wait:1 ~read ~write ~port_in:pin ~port_out:pout;
      vdp = Vdp.create ();
      vdp_ahead = 0;
      main_rom = rom_or_empty main;
      logo_rom = rom_or_empty logo;
      sub_rom = rom_or_empty sub;
      cart = Bytes.make 0 '\000';
      cart_pages = Array.make 8 (-1);
      cart_mapper = Plain (Mirrored Header);
      slot1 = Empty_slot1;
      scc = Scc.create ~mode:Real;
      scc_plus_mode = 0;
      cart_banks = [| 0; 1; 2; 3; 4; 5 |];
      cart_sram = Bytes.make 0 '\000';
      cart_dac = 0;
      cart_sram_bit = 0;
      disk = Bytes.make 0 '\000';
      disk_dma = 0x0080;
      bdos_files = Hashtbl.create 4;
      frames = 0;
      rtc_reg = 0;
      rtc = Rtc.create ();
      con_esc = 0;
      rst30_pending = [];
      disk_interface = No_interface;
      fdc = Wd2793.create ();
      ram = Bytes.make (ram_kb * 1024) ram_power_on_byte;
      mapper = Array.make 4 3;
      ppi_a = 0x00;
      ppi_c = 0x00;
      ppi_ctrl = ppi_bios_mode;
      ppi_latch_a = 0x00;
      ppi_b = 0x00;
      ppi_row = 0;
      ppi_c_high = 0xf;
      slot3_sel = 0x00;
      keys = Array.make (key_rows * 8) false;
      psg = Array.make 16 0;
      psg_latch = 0;
      msx_music;
      music_rom;
      opll = Array.make Ym2413.registers 0;
      opll_latch = 0;
      y8950 = None;
      moonsound = None;
      audio = None;
      joy1 = joystick_idle;
      cassette = None;
      cpu_ref = m_ref;
    }
  in
  m_ref := Some m;
  m

let create ~machine = create_with ~msx_music:true ~machine
let msx_music t = t.msx_music

let palette_entries t = Array.init 16 (Vdp.palette_rgb t.vdp)

let name t = Printf.sprintf "MSX2/C-BIOS (%dKB RAM)" (Bytes.length t.ram / 1024)

(* The sound observer follows the cartridge: a plugged cart's SCC is mixed
   from the T-state it went in, a removed one no longer. *)
let cart_changed t =
  let at = Z80.t_states t.cpu in
  let mode : Scc.mode =
    match t.cart_mapper with
    | Scc_plus _ -> Scc_plus.chip_mode t.scc_plus_mode
    | Plain _ | Konami | Konami_scc | Ascii8 | Ascii16 | Ascii8_sram _ | Ascii16_sram _ | Generic8
    | Generic16 | R_type | Harry_fox | Cross_blaim | Wonder_kid | Super_lode_runner | Majutsushi
    | Neo8 | Neo16 | Ram64 | Scc_cart ->
      Real
  in
  (match t.audio with None -> () | Some a -> Msx_audio.set_scc a ~at None);
  set_cart_dac t ~at 0;
  Scc.set_mode t.scc mode;
  Scc.power_up t.scc;
  match t.audio, scc_weight t.cart_mapper with
  | Some a, Some w -> Msx_audio.set_scc a ~at (Some (t.scc, w))
  | Some _, None | None, _ -> ()

(* The battery RAM of the cart in slot 2 as openMSX has it with no saved file *)
let blank_cart_sram t =
  t.cart_sram <- Bytes.make (cart_sram_size t.cart_mapper) '\xff';
  t.cart_sram_bit <-
    (match t.cart_mapper with
     | Ascii8_sram Wizardry -> wizardry_sram_bit
     | Ascii8_sram (Ascii8_2kb | Ascii8_8kb | Koei) -> (Bytes.length t.cart + 0x1fff) / 0x2000
     | Plain _ | Konami | Konami_scc | Ascii8 | Ascii16 | Ascii16_sram _ | Generic8 | Generic16
     | R_type | Harry_fox | Cross_blaim | Wonder_kid | Super_lode_runner | Majutsushi | Neo8 | Neo16
     | Ram64 | Scc_cart | Scc_plus _ -> 0)

let load_cartridge ?mapper t rom =
  if mapper = Some Ram64 then
    invalid_arg "Msx.load_cartridge: a RAM cartridge has no ROM; use insert_ram_cartridge";
  (match mapper with
   | Some Scc_cart -> if rom <> "" then invalid_arg "Msx.load_cartridge: the SCC cartridge has no ROM"
   | Some (Scc_plus kind) ->
     if String.length rom > Scc_plus.ram_size kind then
       invalid_arg "Msx.load_cartridge: more bytes than the SCC+ cartridge's RAM"
   | Some
       ( Plain _ | Konami | Konami_scc | Ascii8 | Ascii16 | Ascii8_sram _ | Ascii16_sram _
         | Generic8 | Generic16 | R_type | Harry_fox | Cross_blaim | Wonder_kid | Super_lode_runner
         | Majutsushi | Neo8 | Neo16 | Ram64 )
   | None -> ());
  let mapper = match mapper with Some m -> m | None -> guess_mapper rom in
  set_cart t mapper
    (match mapper with
     | Scc_plus kind ->
       (* No ROM: RAM that powers up as 0xFF (openMSX), the given bytes in front. *)
       let ram = Bytes.make (Scc_plus.ram_size kind) '\xff' in
       Bytes.blit_string rom 0 ram 0 (String.length rom);
       ram
     | Plain _ | Konami | Konami_scc | Ascii8 | Ascii16 | Ascii8_sram _ | Ascii16_sram _ | Generic8
     | Generic16 | R_type | Harry_fox | Cross_blaim | Wonder_kid | Super_lode_runner | Majutsushi
     | Neo8 | Neo16 | Ram64 | Scc_cart -> Bytes.of_string rom);
  t.scc_plus_mode <- 0;
  (* ASCII, NEO and Super Lode Runner windows reset to block 0, R-Type's to its
     fixed block and block 0, Wonder Kid's to blocks 0 and 2. The others map
     blocks 0-3. *)
  (match t.cart_mapper with
   | Ascii8 | Ascii8_sram _ | Ascii16 | Ascii16_sram _ | Super_lode_runner | Neo8 | Neo16 ->
     Array.fill t.cart_banks 0 (Array.length t.cart_banks) 0
   | R_type ->
     t.cart_banks.(0) <- r_type_fixed_bank;
     t.cart_banks.(1) <- 0
   | Wonder_kid ->
     t.cart_banks.(0) <- 0;
     t.cart_banks.(1) <- 2
   | Plain _ | Ram64 | Konami | Konami_scc | Generic8 | Generic16 | Majutsushi | Harry_fox
   | Cross_blaim | Scc_cart | Scc_plus _ ->
     Array.iteri (fun i _ -> t.cart_banks.(i) <- i) t.cart_banks);
  blank_cart_sram t;
  cart_changed t

let cart_sram t =
  if Bytes.length t.cart_sram = 0 then None else Some (Bytes.to_string t.cart_sram)

let set_cart_sram t saved =
  let size = Bytes.length t.cart_sram in
  if size = 0 then Error "the cartridge has no battery RAM"
  else if String.length saved <> size then
    Error
      (Printf.sprintf "%d bytes, where this cartridge's battery RAM has %d" (String.length saved) size)
  else begin
    Bytes.blit_string saved 0 t.cart_sram 0 size;
    Ok ()
  end

(* openMSX's ram64k extension (-extb ram64k): a plain MSXRam in primary slot 2,
   not expanded, covering 0x0000-0xFFFF. MSXRam::powerUp fills it with 0xFF.
   Unlike [load_cartridge] the slot selection stays as it is: nothing in a RAM
   cart asks to be booted, and the BIOS RAM search finds it on its own. *)
(* The sound observer follows slot 1: an FM-PAC plugged is mixed from the
   T-state it went in, one removed no longer. *)
let fmpac_for_audio t =
  match t.slot1 with
  | Fmpac_slot1 f -> Some (Fmpac.registers f)
  | Pac_slot1 _ | Empty_slot1 | Msx_audio_slot1 _ -> None

(* What the sound observer starts an MSX-AUDIO from at T-state [at]: the
   registers, a copy of the ADPCM unit and the cartridge kind. *)
let y8950_for_audio t ~at =
  Option.map
    (fun y ->
      { Msx_audio.registers = Y8950.register_file y; adpcm = Y8950.adpcm_at y ~at; periphery = Y8950.periphery y })
    t.y8950

(* The sound observer follows the cartridges: an FM-PAC or an MSX-AUDIO
   plugged is mixed from the T-state it went in, one removed no longer. A
   chip still plugged is left alone, so its notes play on. *)
let slot1_changed t =
  match t.audio with
  | None -> ()
  | Some a -> Msx_audio.set_fmpac a ~at:(Z80.t_states t.cpu) (fmpac_for_audio t)

let msx_audio_changed t =
  match t.audio with
  | None -> ()
  | Some a ->
    let at = Z80.t_states t.cpu in
    Msx_audio.set_y8950 a ~at (y8950_for_audio t ~at)

let has_msx_audio_bios t =
  match t.slot1 with Msx_audio_slot1 _ -> true | Empty_slot1 | Pac_slot1 _ | Fmpac_slot1 _ -> false

(* The MSX-AUDIO with its BIOS is a slot 1 cartridge: whatever takes slot
   1 takes it out, chip and all. *)
let set_slot1 t s =
  let audio_out = has_msx_audio_bios t in
  if audio_out then t.y8950 <- None;
  t.slot1 <- s;
  slot1_changed t;
  if audio_out then msx_audio_changed t

let insert_pac t p = set_slot1 t (Pac_slot1 p)
let insert_fmpac t f = set_slot1 t (Fmpac_slot1 f)
let eject_slot1 t = set_slot1 t Empty_slot1
let slot1 t = t.slot1

let insert_msx_audio ?bios t =
  (match bios with
   | Some b -> set_slot1 t (Msx_audio_slot1 b)
   | None -> if has_msx_audio_bios t then set_slot1 t Empty_slot1);
  let periphery : Y8950.periphery = match bios with Some _ -> Panasonic | None -> Music_module in
  t.y8950 <- Some (Y8950.create ~periphery ());
  msx_audio_changed t

let eject_msx_audio t =
  if has_msx_audio_bios t then set_slot1 t Empty_slot1;
  t.y8950 <- None;
  msx_audio_changed t

let msx_audio_inserted t = t.y8950 <> None

let moonsound_for_audio s = { Msx_audio.fm = Moonsound.register_file s; wave = Moonsound.wave s }

let moonsound_changed t =
  match t.audio with
  | None -> ()
  | Some a ->
    Msx_audio.set_moonsound a ~at:(Z80.t_states t.cpu) (Option.map moonsound_for_audio t.moonsound)

let insert_moonsound ?rom t =
  t.moonsound <- Some (Moonsound.create ?rom ());
  moonsound_changed t

let eject_moonsound t =
  t.moonsound <- None;
  moonsound_changed t

let moonsound_inserted t = Option.is_some t.moonsound

let insert_ram_cartridge t =
  set_cart t Ram64 (Bytes.make ram_cart_bytes '\xff');
  t.cart_banks.(0) <- 0;
  t.cart_banks.(1) <- 1;
  t.cart_banks.(2) <- 2;
  t.cart_banks.(3) <- 3;
  blank_cart_sram t;
  t.scc_plus_mode <- 0;
  cart_changed t

(* --- Disk interface (HLE) -------------------------------------------------
   A game disk boots through a disk interface ROM that rides in the cartridge
   slot: C-BIOS finds its "AB" header and calls INIT, the same slot path a game
   cart uses. The ROM's BIOS entries are not WD2793 code but addresses the step
   loop traps ([disk_trap]); the trap moves whole 512-byte sectors between the
   .dsk image and RAM in OCaml. No floppy controller is emulated -- the sector
   transfer is the whole model. *)

let disk_sector_bytes = 512
let disk_dskio_entry = 0x4010 (* DSKIO; the standard disk BIOS jumptable offset *)
let disk_inienv_entry = 0x4030 (* INIENV; the MSX-DOS kernel init calls this first *)
let disk_bdos_entry = 0xf37d (* MSX DISK-BASIC system-call entry; C = function *)
let disk_rst30_entry = 0x0030 (* inter-slot call vector the disk ROM plants *)
let disk_boot_addr = 0xc000 (* boot sector lands here; entry at +0x1e *)

(* Observation: every disk BIOS entry the boot code hits, so an offline run can
   show what convention the .dsk expects (which addresses, which registers). *)
let disk_calls : (int * int * int * int * int * int) list ref = ref []
(* The sector whose bytes the 0x000C reader is draining at the DMA buffer;
   when the c70A offset passes a sector the reader refills with the next. *)
let disk_last_sector = ref 0
let disk_call_log = ref false
let set_disk_call_log b = disk_call_log := b
let disk_call_entries () = List.rev !disk_calls

(* Observation: every fixed-page-0 BIOS vector the trap below serves, with the
   plain CALL's own return address. A kernel that routes vectors through a
   self-patching trampoline leaves the handler's frame address here, which is
   how "the game called SNSMAT/GTSTCK" is told apart from "the core guessed".
   [(pc, return_address)] in call order. *)
(* Which side of the ROM/RAM boundary a served vector's return address sits on.
   A BIOS ROM body that reaches a fixed page-0 vector returns into the ROM; a
   disk kernel or game returns into RAM.

   This is a defensive record, not a live warning. The trap itself restores
   page 0 to slot 0 before re-executing the trapped instruction, so a ROM body
   that calls 0x0141 from ROM is already running with page 0 on ROM and does
   not trap again -- [From_rom] therefore stays empty on a real run unless the
   ROM re-selects slot 3 in page 0 and calls back into the vector. It is kept
   because that case would be silent otherwise, and because a ledger that
   cannot tell the two apart cannot answer "who called this" at all. *)
type bios_vector_origin =
  | From_rom  (** the main BIOS ROM holds the return address *)
  | From_ram  (** RAM or a DOS load area holds it: an external caller *)

let bios_vector_calls : (int * int * bios_vector_origin) list ref = ref []
let bios_vector_log = ref false
(* Turning the ledger on starts a fresh one, so a live run's entries are only
   the calls made after the flag went on, not whatever a previous run left. *)
let set_bios_vector_log b =
  if b then bios_vector_calls := [];
  bios_vector_log := b
let bios_vector_entries () = List.rev !bios_vector_calls

(* Same page/slot resolution [mem_read] uses, cut down to the one question the
   ledger asks: is this address inside the main BIOS ROM or not? Slot 0 pages 0
   and 1 hold [main_rom] (see the slot table in [mem_read]); every other slot
   holding the address is RAM, a DOS load area, or a cartridge. *)
let bios_vector_origin m addr =
  let a = addr land 0xffff in
  let page = a lsr 14 in
  let slot =
    match page with
    | 0 -> m.ppi_a land 3
    | 1 -> (m.ppi_a lsr 2) land 3
    | 2 -> (m.ppi_a lsr 4) land 3
    | _ -> (m.ppi_a lsr 6) land 3
  in
  if slot = 0 && page <= 1 && Bytes.length m.main_rom > 0 then From_rom
  else From_ram

(* Per-function BDOS call counts, for boot diagnosis: which functions a
   loader actually exercises (_RDBLK 27 calls in Sangokushi II's loader). *)
let bdos_call_counts : int array = Array.make 256 0

(* 실제 디스크 ROM(예: NMS8250 덤프, cbios_disk.rom). 앞 16KB 를 쓴다.
   cbios_disk.rom 은 헤더 0x4000-0x400F 가 비어 카트로 못 띄우므로 AB + INIT
   벡터만 얹는다. ROM 이 자기 헤더("AB" + INIT 벡터)를 이미 가지면 그대로
   쓴다 — C-BIOS 가 ROM 자기 INIT(하드웨어 초기화·page0 프리미티브 설치·부트
   절차)을 실행하게 한다. 파일은 호출자가 읽는다. *)
type disk_rom = Bytes.t

let disk_rom_of_string rom =
  if String.length rom < disk_rom_size then
    Error (Printf.sprintf "disk ROM is %d bytes; it needs at least %d"
             (String.length rom) disk_rom_size)
  else begin
    let b = Bytes.of_string (String.sub rom 0 disk_rom_size) in
    if not (Bytes.get b 0 = 'A' && Bytes.get b 1 = 'B') then begin
      Bytes.set b 0 'A';
      Bytes.set b 1 'B';
      Bytes.set b 2 (Char.chr (disk_inienv_entry land 0xff));
      Bytes.set b 3 (Char.chr ((disk_inienv_entry lsr 8) land 0xff))
    end;
    Ok b
  end

(* The disk HLE (the DSKIO and BDOS traps) writes the image behind the
   controller's back, so the controller drops the track it holds. *)
let hle_wrote_disk t disk =
  t.disk <- disk;
  Wd2793.image_written t.fdc

(* Move [count] 512-byte sectors between the disk image and RAM. [write] false
   reads disk -> RAM. Sectors past the image read as zero and drop on write, the
   way a real controller reports a seek error; the caller sets the flags. *)
let disk_transfer t ~write ~sector ~count ~addr =
  let len = Bytes.length t.disk in
  for s = 0 to count - 1 do
    let disk_off = (sector + s) * disk_sector_bytes in
    for i = 0 to disk_sector_bytes - 1 do
      let mem = (addr + (s * disk_sector_bytes) + i) land 0xffff in
      let doff = disk_off + i in
      if write then begin
        if doff < len then Bytes.set t.disk doff (Char.chr (mem_read t mem))
      end
      else begin
        let v = if doff < len then Char.code (Bytes.get t.disk doff) else 0 in
        mem_write t mem v
      end
    done
  done;
  if write then hle_wrote_disk t t.disk

(* --- FAT12 read-only file system on the .dsk image -----------------------
   Enough of FAT12 to find a file in the root directory and read its bytes, so
   the BDOS trap can load MSXDOS.SYS (and whatever the boot opens). The BPB is in
   the boot sector; only fields the reader needs are decoded. *)

let dsk_u8 t off = if off < Bytes.length t.disk then Char.code (Bytes.get t.disk off) else 0
let dsk_u16 t off = dsk_u8 t off lor (dsk_u8 t (off + 1) lsl 8)

let rec ilog2 n = if n <= 1 then 0 else 1 + ilog2 (n / 2)

type fat12 = {
  bytes_per_sec : int;
  sec_per_clus : int;
  sec_per_fat : int;
  root_start_sec : int;
  root_entries : int;
  data_start_sec : int;
  fat_start_sec : int;
}

let fat12_of t =
  let bytes_per_sec = dsk_u16 t 0x0b in
  let sec_per_clus = dsk_u8 t 0x0d in
  let reserved = dsk_u16 t 0x0e in
  let num_fats = dsk_u8 t 0x10 in
  let root_entries = dsk_u16 t 0x11 in
  let sec_per_fat = dsk_u16 t 0x16 in
  let root_start_sec = reserved + (num_fats * sec_per_fat) in
  let root_sectors = ((root_entries * 32) + bytes_per_sec - 1) / bytes_per_sec in
  { bytes_per_sec; sec_per_clus; sec_per_fat; root_start_sec; root_entries;
    data_start_sec = root_start_sec + root_sectors; fat_start_sec = reserved }

(* Next cluster in the FAT12 chain (12 bits packed, low/high nibble by parity). *)
let fat12_next t fs cluster =
  let base = fs.fat_start_sec * fs.bytes_per_sec in
  let off = base + (cluster * 3 / 2) in
  let v = dsk_u8 t off lor (dsk_u8 t (off + 1) lsl 8) in
  if cluster land 1 = 0 then v land 0xfff else (v lsr 4) land 0xfff

(* The 11-byte directory name (8+3, space padded) of the root entry, uppercased
   the way a stored FAT name already is. *)
let fat12_find t fs name11 =
  let entry_at i = (fs.root_start_sec * fs.bytes_per_sec) + (i * 32) in
  let rec scan i =
    if i >= fs.root_entries then None
    else
      let e = entry_at i in
      let first = dsk_u8 t e in
      if first = 0x00 then None (* no more entries *)
      else if first = 0xe5 then scan (i + 1) (* deleted *)
      else
        let matches = ref true in
        for k = 0 to 10 do
          if dsk_u8 t (e + k) <> Char.code name11.[k] then matches := false
        done;
        if !matches then Some e else scan (i + 1)
  in
  scan 0

(* The whole file's bytes, walking its cluster chain up to the directory size. *)
let fat12_read t fs dir_entry =
  let start = dsk_u16 t (dir_entry + 0x1a) in
  let size =
    dsk_u8 t (dir_entry + 0x1c)
    lor (dsk_u8 t (dir_entry + 0x1d) lsl 8)
    lor (dsk_u8 t (dir_entry + 0x1e) lsl 16)
    lor (dsk_u8 t (dir_entry + 0x1f) lsl 24)
  in
  let out = Buffer.create size in
  let clus_bytes = fs.sec_per_clus * fs.bytes_per_sec in
  let rec walk cluster =
    if cluster < 2 || cluster >= 0xff8 || Buffer.length out >= size then ()
    else begin
      let sec = fs.data_start_sec + ((cluster - 2) * fs.sec_per_clus) in
      let off = sec * fs.bytes_per_sec in
      for i = 0 to clus_bytes - 1 do
        if Buffer.length out < size then Buffer.add_char out (Bytes.get t.disk (off + i))
      done;
      walk (fat12_next t fs cluster)
    end
  in
  walk start;
  Buffer.to_bytes out

let fat12_open t name11 =
  if Bytes.length t.disk = 0 then None
  else
    let fs = fat12_of t in
    match fat12_find t fs name11 with
    | None -> None
    | Some e -> Some (fat12_read t fs e)

(* Root-directory entries (byte offsets into the image) whose 8+3 name matches
   [pattern11], '?' standing for any byte, in directory order. Deleted entries
   and the volume label are skipped. *)
let fat12_search t fs pattern11 =
  let hits = ref [] in
  (try
     for i = 0 to fs.root_entries - 1 do
       let e = (fs.root_start_sec * fs.bytes_per_sec) + (i * 32) in
       let first = dsk_u8 t e in
       if first = 0x00 then raise Exit;
       if first <> 0xe5 && dsk_u8 t (e + 11) land 0x08 = 0 then begin
         let ok = ref true in
         for k = 0 to 10 do
           let p = pattern11.[k] in
           if p <> '?' && Char.code p <> dsk_u8 t (e + k) then ok := false
         done;
         if !ok then hits := e :: !hits
       end
     done
   with Exit -> ());
  List.rev !hits

(* MSX-DOS 1 kernel, served in OCaml.

   A DOS 1 disk boots through a standard MSXDOS.SYS, which only runs on a
   machine whose disk ROM leaves RAM work areas and driver entry points the
   kernel then calls (a CALL 4030h answers where the DOS may relocate itself;
   openMSX shows the kernel jumping into the NMS8250 ROM's internals after
   that). A disk ROM that is not the real one cannot answer. What the kernel
   gives its programs is small: it loads COMMAND.COM at 0100h and COMMAND.COM
   runs AUTOEXEC.BAT through BDOS calls, which [disk_trap] already serves at
   0F37Dh. So when the boot sector jumps into the loaded MSXDOS.SYS, this
   plants what the kernel would leave in page 0, loads COMMAND.COM the way the
   kernel does and runs it, instead of running the kernel image.

   The planted addresses are the ones openMSX shows for the NMS8250 DOS: the
   warm boot vector at 0000h jumps to E203h, the BDOS entry at 0005h to
   DC06h (so (0006h), the top of the TPA, reads DC06h), RDSLT, WRSLT, CALSLT
   and ENASLT at 000Ch, 0014h, 001Ch and 0024h to E404h, E425h, E465h and
   E4ACh, the interrupt vector at 0038h to E3BFh. [disk_trap] serves each
   target address; RST 30h is left to the trap that serves it for the
   warm-up replay. *)
let dos1_warm_boot = 0xe203
let dos1_bdos = 0xdc06
let dos1_irq = 0xe3bf
let dos1_rdslt = 0xe404
let dos1_wrslt = 0xe425
let dos1_calslt = 0xe465
let dos1_enaslt = 0xe4ac

(* Page-0 vectors the DOS kernel installs, and where they lead. RST 30h is
   left to the trap that already serves it. *)
let dos1_vectors =
  [ 0x0c, dos1_rdslt; 0x14, dos1_wrslt; 0x1c, dos1_calslt; 0x24, dos1_enaslt;
    0x38, dos1_irq ]

(* Console output goes through the BIOS, as the DOS kernel sends it. The
   BDOS trap jumps into one of three routines with the caller's return
   address on the stack. They call [dos1_chput] and [dos1_chget], addresses
   [disk_trap] serves by running the BIOS routine with page 0 on the BIOS.
   The fixed BIOS vectors in page 0 cannot carry this: a DOS program's
   default DTA (0080h-00FFh) overlaps 009Fh and 00A2h, and its data is not a
   vector. CONOUT: LD A,E / JP CHPUT. STROUT: print (DE) up to '$'. CONIN:
   CHGET, then the key is echoed. BUFIN: a line of keys. *)
let dos1_chput = 0xe540
let dos1_chget = 0xe543
let dos1_conout_stub = 0xe500
let dos1_strout_stub = 0xe504
let dos1_conin_stub = 0xe520
let dos1_linein_stub = 0xe560

(* Where a directory search stands: the number of entries it has returned,
   a word in the kernel's data area, which a program does not touch. *)
let dos1_search_count = 0xe310
let dos1_console_stubs =
  [ dos1_conout_stub,
    [ 0x7b; 0xc3; dos1_chput land 0xff; dos1_chput lsr 8 ];
    dos1_strout_stub,
    [ 0x1a;                   (* LD A,(DE) *)
      0xfe; 0x24;             (* CP '$' *)
      0xc8;                   (* RET Z *)
      0xd5;                   (* PUSH DE *)
      0xcd; dos1_chput land 0xff; dos1_chput lsr 8;
      0xd1;                   (* POP DE *)
      0x13;                   (* INC DE *)
      0x18; 0xf4 ];           (* JR STROUT *)
    dos1_conin_stub,
    [ 0xcd; dos1_chget land 0xff; dos1_chget lsr 8;  (* waits for a key *)
      0xf5;                   (* PUSH AF *)
      0xcd; dos1_chput land 0xff; dos1_chput lsr 8;  (* _CONIN echoes the key *)
      0xf1;                   (* POP AF *)
      0xc9 ];
    (* _BUFIN: DE = [max; length; text...]. Keys come from CHGET and echo
       through CHPUT; CR ends the line, BS takes the last key back, control
       keys and keys past [max] are dropped. The routine at 0E5A0h (CHPUT
       with HL, BC and DE kept) is called by it. *)
    dos1_linein_stub,
    [
      0x62; 0x6b; 0x23; 0x23; 0x06; 0x00; 0xe5; 0xc5;
      0xd5; 0xcd; 0x43; 0xe5; 0xd1; 0xc1; 0xe1; 0xfe;
      0x0d; 0x28; 0x23; 0xfe; 0x08; 0x28; 0x12; 0xfe;
      0x20; 0x38; 0xeb; 0x4f; 0x1a; 0xb8; 0x28; 0xe6;
      0x79; 0x77; 0x23; 0x04; 0xcd; 0xa0; 0xe5; 0x18;
      0xdd; 0x78; 0xb7; 0x28; 0xd9; 0x05; 0x2b; 0x3e;
      0x08; 0xcd; 0xa0; 0xe5; 0x18; 0xd0; 0x3e; 0x0d;
      0xcd; 0xa0; 0xe5; 0x13; 0x78; 0x12; 0x1b; 0xc9;
      0xe5; 0xc5; 0xd5; 0xcd; 0x40; 0xe5; 0xd1; 0xc1;
      0xe1; 0xc9 ] ]

(* The bytes of MSXDOS.SYS that identify the standard kernel: the JP 0200h at
   its start and, at 0238h, LD SP,9000h / LD HL,F1C9h / CALL 4030h. *)
let dos1_kernel_image t =
  let at a = mem_read t a in
  at 0x100 = 0xc3 && at 0x101 = 0x00 && at 0x102 = 0x02
  && at 0x238 = 0x31 && at 0x239 = 0x00 && at 0x23a = 0x90
  && at 0x23e = 0xcd && at 0x23f = 0x30 && at 0x240 = 0x40

(* True while page 0 shows the vectors [dos1_start] planted. *)
let dos1_planted t =
  t.ppi_a land 3 = 3
  && mem_read t 0x00 = 0xc3 && mem_read t 0x01 = dos1_warm_boot land 0xff
  && mem_read t 0x02 = dos1_warm_boot lsr 8
  && mem_read t 0x05 = 0xc3 && mem_read t 0x06 = dos1_bdos land 0xff
  && mem_read t 0x07 = dos1_bdos lsr 8

(* Loads COMMAND.COM at 0100h and starts it. False when the disk has none. *)
let dos1_start t ~cold =
  match fat12_open t "COMMAND COM" with
  | None -> false
  | Some com ->
    let n = min (Bytes.length com) (dos1_bdos - 0x100) in
    for i = 0 to n - 1 do
      mem_write t (0x100 + i) (Char.code (Bytes.get com i))
    done;
    let plant a bytes = List.iteri (fun i b -> mem_write t (a + i) b) bytes in
    plant 0x00 [ 0xc3; dos1_warm_boot land 0xff; dos1_warm_boot lsr 8; 0x00; 0x00;
                 0xc3; dos1_bdos land 0xff; dos1_bdos lsr 8 ];
    List.iter (fun (a, dest) -> plant a [ 0xc3; dest land 0xff; dest lsr 8 ]) dos1_vectors;
    List.iter (fun (a, bytes) -> plant a bytes) dos1_console_stubs;
    List.iter
      (fun fcb ->
        mem_write t fcb 0;
        for i = 1 to 11 do mem_write t (fcb + i) 0x20 done)
      [ 0x5c; 0x6c ];
    (* Power-on RAM is not what the kernel's data area holds; a warm boot
       keeps what COMMAND.COM left there (AUTOEXEC.BAT runs once). *)
    if cold then for a = 0xdb00 to 0xe31e do mem_write t a 0 done;
    (* A DOS program sees RAM in all four pages: slot 3, sub-slot 2. *)
    t.ppi_a <- 0xff;
    t.slot3_sel <- 0xaa;
    Hashtbl.reset t.bdos_files;
    t.disk_dma <- 0x0080;
    Z80.set_sp t.cpu 0xe200;
    Z80.set_af t.cpu 0x0100;
    Z80.set_bc t.cpu n;
    Z80.set_de t.cpu 0;
    Z80.set_hl t.cpu n;
    Z80.set_pc t.cpu 0x0100;
    true

let insert_cassette t cas =
  match Cassette.of_cas cas with
  | Error e -> Error e
  | Ok tape ->
    t.cassette <- Some (Cassette.insert tape ~cycle:(Z80.t_states t.cpu));
    Ok ()

let load_disk ?(interface_rom = false) ?disk_rom t dsk =
  t.disk <- Bytes.of_string dsk;
  Wd2793.disk_changed t.fdc;
  Hashtbl.reset t.bdos_files;
  t.disk_dma <- 0x0080;
  (* The interface sits in slot 3-3, its own slot, so a cartridge in slot
     2 stays plugged (an NMS 8250 with a Konami SCC cart and a game disk).
     No ROM shows during the warm-up of the replay path ({!boot_disk}).
     [~interface_rom:true] shows the stub from the start: C-BIOS finds its
     "AB" header and calls INIT, as it finds MSX-MUSIC's in 3-1, and the
     stub's INIT enters the boot sector there and then, in the middle of the
     BIOS's own start. Sangokushi II's loader, entered so, calls the BIOS and
     the machine reboots (observed, #11). In a 720-frame warm-up that loader
     was already polling at f~240, and the replay landed on that polluted
     state (pc=e1dc stall, 9/9 in the lane).
     {!boot_disk} mounts the ROM at replay time, when a 2nd-stage loader
     that walks EXPTBL looking for a disk interface (Rune Master's kernel)
     needs its "AB" header findable.

     A real ROM's own code drives the WD2793 model and the traps stand
     back: its MSX-DOS boot plants its own entry at 0xF37D, and a trap
     serving that address answered the unmade function C=0x91 with 0xFF;
     the kernel retried 101 times and stopped (observed 09-11).

     A machine restored from format 12 or older keeps the wiring its
     program saw (see [Cart_interface]): the stub goes in the cart buffer.
     A real ROM replaced that buffer then, so it empties it now. *)
  match t.disk_interface, disk_rom with
  | Cart_interface, None ->
    if interface_rom then
      load_cartridge ~mapper:(Plain (Mirrored Header)) t (Bytes.to_string hle_interface_rom)
  | Cart_interface, Some real ->
    load_cartridge ~mapper:(Plain (Mirrored Header)) t "";
    t.disk_interface <- Real_interface (Bytes.copy real)
  | (No_interface | Hle_interface | Real_interface _), Some real ->
    t.disk_interface <- Real_interface (Bytes.copy real)
  | (No_interface | Hle_interface | Real_interface _), None ->
    t.disk_interface <- (if interface_rom then Hle_interface else No_interface)

let disk_image t =
  if Bytes.length t.disk = 0 then None else Some (Bytes.to_string t.disk)

let change_disk t image =
  let size = String.length image in
  if Bytes.length t.disk = 0 then Error "no disk drive is loaded"
  else if size = 0 || size mod disk_sector_bytes <> 0 then
    Error "disk image must contain complete 512-byte sectors"
  else begin
    let disk = Bytes.of_string image in
    t.disk <- disk;
    (* openMSX DiskChanger::changeDisk: the next read of 0x7FFD reports
       the change, so the disk ROM reads the FAT again. *)
    Wd2793.disk_changed t.fdc;
    Hashtbl.reset t.bdos_files;
    Ok ()
  end

(* The warm-up replay of the Disk ROM's second-stage call (MSX2 Technical
   Handbook ch.3 step 7), for harnesses and lanes: after the C-BIOS boot run
   (720 frames plants the F380 inter-slot primitives in RAM), this puts the
   machine where that call leaves it -- boot sector at 0xC000, RAM in page 0,
   a call to 0xC01E with carry set so the sector's [RET NC] falls through
   into its loader. The cart-INIT path this module also wires boots the same
   sector, but a game's first stage then calls back into C-BIOS BIOS entries
   that reboot the machine (observed: Sangokushi II restarts at f~330); this
   replay is the path that reaches the title screen. *)
(* The interface's slot id (0x80 | sub << 2 | primary): 3-3, or slot 2 for a
   machine restored from format 12 or older. *)
let interface_slot_id = 0x8f
let interface_slot2_id = 0x02

(* The replay's slot selection: pages 0, 2 and 3 on slot 3-2 (the RAM
   mapper), page 1 on the interface. *)
let replay_ppi = 0xff
let replay_slot3 = 0xae
let replay_ppi_slot2 = 0xfb
let replay_slot3_slot2 = 0xaa
let slttbl_slot3 = 0xfcc8

let boot_disk t =
  if Bytes.length t.disk = 0 then Error "no disk loaded"
  else if Bytes.length t.disk < 512 then Error "boot sector unreadable"
  else begin
    (* 워밍업 동안 슬롯 뷰에 없던 인터페이스 ROM 을 재생 시점에 장착한다.
       이미 올라온 ROM(interface_rom 경로, 실ROM)은 그대로 둔다. *)
    let cart_buffer =
      match t.disk_interface with
      | No_interface ->
        t.disk_interface <- Hle_interface;
        false
      | Hle_interface | Real_interface _ -> false
      | Cart_interface ->
        (* format 12 and older: the stub rides in the cart buffer unless a
           ROM cart holds it; a sound cart's buffer is RAM or empty, never
           a ROM to keep *)
        let holds_rom =
          match t.cart_mapper with
          | Scc_cart | Scc_plus _ -> false
          | Plain _ | Konami | Konami_scc | Ascii8 | Ascii16 | Ascii8_sram _ | Ascii16_sram _
          | Generic8 | Generic16 | R_type | Harry_fox | Cross_blaim | Wonder_kid | Super_lode_runner
          | Majutsushi | Neo8 | Neo16 | Ram64 ->
            Bytes.length t.cart >= disk_rom_size
        in
        if not holds_rom then begin
          set_cart t (Plain (Mirrored Header)) (Bytes.copy hle_interface_rom);
          blank_cart_sram t;
          t.cart_banks.(0) <- 0;
          t.cart_banks.(1) <- 1;
          t.cart_banks.(2) <- 2;
          t.cart_banks.(3) <- 3;
          t.scc_plus_mode <- 0;
          cart_changed t
        end;
        true
    in
    (* 배선 시드를 부트섹터 심기보다 먼저: transfer 의 쓰기는 현재 ppi·서브
       슬롯 뷰를 따라가므로, 호출자가 남긴 배선(예: page3 가 sub ROM 을 보는
       조합)에서 심으면 부트섹터가 사라진다(fat12_write_test 실측 — 서브0 이
       RAM 이던 예전 배선에선 우연히 성공). page0·2·3 = 슬롯3-서브2(RAM 매퍼),
       page1 = 인터페이스(3-3, format 12 이하에서 복원한 기계는 슬롯 2) 의 재생
       배선을 먼저 둔다 — 실기의 디스크 ROM 이 부트 섹터를 부를 때 page 1 은
       그 ROM 이다. *)
    t.ppi_a <- (if cart_buffer then replay_ppi_slot2 else replay_ppi);
    (* 정본 NMS8250 배치 — 슬롯3 은 3-0=sub ROM, 3-2=RAM, 3-3=FDC. 실기의
       디스크 ROM 부트는 EXPTBL(슬롯 확장)과 RAMAD0-3(RAM 이 사는 슬롯)을
       채워 두는데 C-BIOS 워밍업은 그 기록을 남기지 않는다 — EXPTBL 을 훑는
       2nd stage 커널(룬마스터 II)이 드라이브를 못 찾아 슬롯 순회가 끝나지
       않았다(실측). RAMAD0-3 = RAM 슬롯의 식별자 0x80|(2<<2)|3 = 0x8B. *)
    t.slot3_sel <- (if cart_buffer then replay_slot3_slot2 else replay_slot3);
    disk_transfer t ~write:false ~sector:0 ~count:1 ~addr:0xc000;
    mem_write t 0xfcc4 0x80;
    for i = 0 to 3 do
      mem_write t (0xfcc5 + i) 0x00;
      mem_write t (0xf340 + i) 0x8b
    done;
    (* SLTTBL holds each expanded slot's secondary slot register as the BIOS
       last wrote it; slot 3's is the one set above, page 1 on the
       interface. *)
    mem_write t slttbl_slot3 t.slot3_sel;
    (* What a real disk ROM's INIT leaves for the BIOS, which the warm-up
       replay skips (#147). Europa Sensen's boot sector needs both:
       - DRVTBL (0xFB21): drive count, then the interface's slot id. It halts
         on "Reset and hold CTRL!" unless the count is 1. This machine has one
         floppy drive, behind the interface in slot 3-3.
       - H.PHYD (0xFFA7), the BIOS's physical-disk-I/O hook: RST 30h, the slot
         byte, the address of DSKIO in the interface ROM, RET. The boot sector
         loads its program with CALL 0xFFA7 and the standard DSKIO registers.
       A real ROM writes both itself. *)
    (match t.disk_interface with
     | Real_interface _ -> ()
     | No_interface | Hle_interface | Cart_interface ->
       let slot_id = if cart_buffer then interface_slot2_id else interface_slot_id in
       let drvtbl = 0xfb21 and h_phyd = 0xffa7 in
       mem_write t drvtbl 1;
       mem_write t (drvtbl + 1) slot_id;
       List.iteri
         (fun i b -> mem_write t (h_phyd + i) b)
         [ 0xf7; slot_id; disk_dskio_entry land 0xff; disk_dskio_entry lsr 8; 0xc9 ]);
    t.rst30_pending <- [];
    (* KEYBUF 에 스페이스 하나를 미리 넣어둔다 — 룬마스터 1 의 커널은
       워밍업 재생 구간(720 프레임) 안에서 CONIN 을 부르고(실측 ≈409) 빈
       링을 받으면 재시도 없이 다른 경로로 간다. 재생은 녹화된 입력의
       재생이라 --tap-key 가 이 창에 닿을 수 없으므로, "로딩 중 미리
       눌린 키"를 심는다(실기의 'Insert disk and hit a key' 대응). *)
    mem_write t 0xfbf0 0x20;
    mem_write t 0xf3f8 0xf1;
    mem_write t 0xf3fa 0xf0;
    (* 확장 훅들에 RET 을 심는다 — 실기는 C-BIOS INIT 이 부팅하며 모든
       훅을 RET(기본 무동작)으로 초기화한다. 워밍업 재생은 그 INIT 을
       건너뛰므로 훅이 빈 RAM(0=NOP)으로 남고, KEYINT 의 H_STKE(0xFEDA)
       호출이 NOP 미끄럼으로 빠져 흐름이 엉뚱한 곳에 갇힌다(룬마스터 1
       하이브리드 실측: 1b19 call feda 스핀). H_KEYI(0xFD9A) 는 게임이
       스왑하므로 건드리지 않는다. *)
    List.iter (fun a -> mem_write t a 0xc9)
      [ 0xfed0; 0xfed5; 0xfeda; 0xfedf ];
    (* SCNCNT(0xF3F6) 를 성숙 주기(3) 로 시드한다. KEYINT 의 키 스캔은 이 카운터가
       0 까로 내려올 때만 도는데, 재생 시점의 RAM 이 부팅 직후(0) 라면 첫 스캔이
       256 인터럽트 뒤에야 온다. 실기는 디스크 로딩 동안 카운터가 이미 성숙해
       게임 첫 프레임부터 스캔이 돈다. "PRESS SPACE KEY" 타이틀이 스페이스를
       못 받고 타임아웃 리셋을 거는 것(룬마스터 1)이 이 창 때문이었다.
       게임이 로드되며 매퍼를 다시 배선하면(룬마스터 1 은 page3 을 seg0 으로
       돌린다) 시드한 물리 세그먼트가 보이지 않게 되므로, page3 이 가리킬 수
       있는 세그먼트 전부에 심는다 — 0xF3F6 매핑이 어느 물리로 갈려도 성숙해
       있어야 실기의 "로딩 끝난 상태"와 같다. *)
    let saved_p3 = t.mapper.(3) in
    let nseg = Bytes.length t.ram / 0x4000 in
    for s = 0 to nseg - 1 do
      t.mapper.(3) <- s;
      mem_write t 0xf3f6 3;
      (* The boot sector reloads SP from 0xF674 ("ld sp,(0f674h)"); a real
         disk ROM leaves the system stack pointer there. Unseeded it reads
         garbage inside the 0xC000s, so the growing call stack chews through
         the kernel's own code at 0xC5xx and every later "mystery jump" is
         corrupted code, not logic. Park it just under the one we set. *)
      mem_write t 0xf674 0x1f;
      mem_write t 0xf675 0xf5
    done;
    t.mapper.(3) <- saved_p3;
    Z80.set_sp t.cpu 0xf51f;
    Z80.set_af t.cpu ((0x00 lsl 8) lor 0x01);
    Z80.set_pc t.cpu 0xc01e;
    Ok ()
  end

let bdos_counts () = bdos_call_counts

(* The standard disk BIOS jumptable entries at 0x4013+ (DSKCHG/GETDPB/CHOICE/
   DSKFMT) and the loader-observed DSKIO convention at 0x4013 (A=drive,
   C=sectors, DE=logical sector, HL=buffer — not the 0x4010 B-register one):
   a Sangokushi II boot sector calls these on its side of the interface ROM.
   Success drops carry, failure sets carry and a code in A. *)
let serve_disk_entry t pc =
  let cpu = t.cpu in
  if !disk_call_log then
    disk_calls := (pc, Z80.dump_a cpu, Z80.dump_bc cpu, Z80.dump_de cpu,
                   Z80.dump_hl cpu, Z80.dump_f cpu) :: !disk_calls;
  let ret =
    let sp = Z80.dump_sp cpu in
    let r = mem_read t sp lor (mem_read t (sp + 1) lsl 8) in
    Z80.set_sp cpu ((sp + 2) land 0xffff);
    r
  in
  let af_ok a = Z80.set_af cpu ((a lsl 8) land 0xff00) in
  (match pc with
   | 0x4013 ->
     let drive = Z80.dump_a cpu in
     let count = Z80.dump_bc cpu land 0xff in
     let start = Z80.dump_de cpu in
     let buf = Z80.dump_hl cpu in
     if drive <> 0 || Bytes.length t.disk = 0 then
       Z80.set_af cpu ((0x0c lsl 8) lor 0x01)
     else begin
       disk_transfer t ~write:false ~sector:start ~count ~addr:buf;
       (* 이미지 밖 섹터는 0으로 읽힌다 — 디스크 트랩 계약상 성공. *)
       af_ok (Z80.dump_a cpu)
     end
   | 0x4016 ->
     Z80.set_bc cpu (Z80.dump_bc cpu land 0xff00);
     af_ok (Z80.dump_a cpu)
   | 0x4019 ->
     let hl = Z80.dump_hl cpu in
     (* 표준 2DD(9섹터 2헤드) DPB. *)
     String.iteri
       (fun j c -> mem_write t ((hl + j) land 0xffff) (Char.code c))
       "\xf9\x09\x02\x02\x02\x01\x01\x02\x70\x00\x0a\xf5\x03\xf9\x02\x00";
     af_ok (Z80.dump_a cpu)
   | 0x401c ->
     Z80.set_bc cpu (Z80.dump_bc cpu land 0xff00);
     af_ok (Z80.dump_a cpu)
   | 0x401f ->
     Z80.set_af cpu ((0x0d lsl 8) lor 0x01) (* write-protect *)
   | _ -> ());
  Z80.set_pc cpu ret

let disk_entry_pc = function
  | 0x4013 | 0x4016 | 0x4019 | 0x401c | 0x401f -> true
  | _ -> false

(* True while the byte the CPU would fetch at [addr] is still a power-on fill
   (0x00 or 0xFF), i.e. nothing was ever planted there. A program that owns
   page 0 and runs its own code across a BIOS vector address (Europa Sensen's
   bootstrap executes LD BC,0080 at 0x0156) is not calling the BIOS; its
   bytes there are not a fill. *)
let page0_byte_untouched t addr =
  let b = mem_read t addr in
  b = 0x00 || b = 0xff

(* An inter-slot callee returns to an address, not to a slot wiring: the code
   at the caller's return address may share its address with BIOS code that
   runs under the other wiring (the C-BIOS routine at 0x2511 ran while a DOS
   program's CALSLT return point 0x2511 was pending, and the early restore
   put the program's RAM over the BIOS mid-routine). So the callee returns
   to [slot_return_trap], an address no code runs at, and the trap there
   restores the wiring and continues at the real return address. *)
let slot_return_trap = 0xfffe

(* Puts [slot_return_trap] in place of the return address at SP, which it
   gives back. *)
let return_through_trap t =
  let sp = Z80.dump_sp t.cpu in
  let ret = mem_read t sp lor (mem_read t ((sp + 1) land 0xffff) lsl 8) in
  mem_write t sp (slot_return_trap land 0xff);
  mem_write t ((sp + 1) land 0xffff) (slot_return_trap lsr 8);
  ret

(* RST 30h 트램펄린 — 실기의 디스크 ROM 이 0x0030 에 깔아 두던 인터슬롯
   핸들러 대역. RST 30h 가 push 한 반환주소는 서술자(slot 1 + 주소 2)를
   가리킨다: 서술자를 읽고, 그 자리에 서술자 건너뛴 복귀 주소를 심은 뒤
   대상 페이지의 슬롯 배선을 돌려 대상으로 건다. 대상의 RET 이 복귀 주소로
   돌아오면 disk_trap 이 배선을 되돌린다. page0 이 RAM(워밍업 재생 경로)
   일 때만 건다 — C-BIOS 부팅 중(page0 = main ROM)의 자기 RST 30h 사용은
   ROM 코드가 직접 처리한다 (실측: 카트 INIT 호출). *)
(* Puts [page] on the slot [slot] names for an inter-slot call returning to
   [return_pc], and says what to put back there: the primary slot register,
   and for an expanded slot 3 target also the secondary one, which the
   call changes for that page (not for page 3, whose secondary register
   sits in the page itself). *)
let switch_page_slot t ~slot ~page ~return_pc =
  let shift = page * 2 in
  let pending = { return_pc; saved_ppi_a = t.ppi_a; saved_slot3 = None; continue_at = None } in
  t.ppi_a <- (t.ppi_a land (lnot (3 lsl shift) land 0xff)) lor ((slot land 3) lsl shift);
  if slot land 0x80 <> 0 && slot land 3 = 3 && page <> 3 then begin
    let saved = t.slot3_sel in
    t.slot3_sel <- (t.slot3_sel land lnot (3 lsl shift)) lor (((slot lsr 2) land 3) lsl shift);
    { pending with saved_slot3 = Some saved }
  end
  else pending

let serve_rst30 t =
  let cpu = t.cpu in
  let sp = Z80.dump_sp cpu in
  let rd16 a = mem_read t a lor (mem_read t ((a + 1) land 0xffff) lsl 8) in
  let wr16 a v =
    mem_write t a (v land 0xff);
    mem_write t ((a + 1) land 0xffff) (v lsr 8)
  in
  let desc = rd16 sp in
  let slot = mem_read t desc in
  let addr = rd16 ((desc + 1) land 0xffff) in
  wr16 sp ((desc + 3) land 0xffff);
  t.rst30_pending <- switch_page_slot t ~slot ~page:(addr lsr 14) ~return_pc:((desc + 3) land 0xffff)
                     :: t.rst30_pending;
  addr

(* A slot id as RDSLT, WRSLT, CALSLT and ENASLT take it: bits 1..0 the primary
   slot, and for an expanded slot 3 bit 7 set with bits 3..2 the sub-slot.
   Slot 0 is not recognised: 0x00 is also what a stream read passes in A. *)
let is_slot_id a = a >= 1 && (a land 0x80 <> 0 || a land 3 <> 0)

(* Runs [f] with the page holding [addr] showing the slot [slot] names, then
   puts the slot registers back. *)
let with_slot_view t ~slot ~addr f =
  let shift = ((addr lsr 14) land 3) * 2 in
  let primary = slot land 3 and sub = (slot lsr 2) land 3 in
  let saved_ppi = t.ppi_a and saved_sl3 = t.slot3_sel in
  t.ppi_a <- (t.ppi_a land (lnot (3 lsl shift) land 0xff)) lor (primary lsl shift);
  if primary = 3 then
    t.slot3_sel <- (t.slot3_sel land lnot (3 lsl shift)) lor (sub lsl shift);
  let r = f () in
  t.ppi_a <- saved_ppi;
  t.slot3_sel <- saved_sl3;
  r

(* Returns from a vector served in OCaml: pops the return address. *)
let return_from_vector t =
  let sp = Z80.dump_sp t.cpu in
  let ret = mem_read t sp lor (mem_read t ((sp + 1) land 0xffff) lsl 8) in
  Z80.set_sp t.cpu ((sp + 2) land 0xffff);
  Z80.set_pc t.cpu ret

(* CALSLT (BIOS 0x001C) served in OCaml for the warm-up replay, where page 0
   is RAM and the real BIOS entry is not visible. Contract per the C-BIOS
   source: IY high byte = target slot in RDSLT's A format (0x80 | sub<<2 |
   primary; 0 = slot 0), IX = address to call. We repoint the target's page
   at that slot, register the restore like an RST 30h return, and jump. *)
let serve_calslt t =
  let cpu = t.cpu in
  let slot = (Z80.dump_iy cpu lsr 8) land 0xff in
  let target = Z80.dump_ix cpu in
  let sp = Z80.dump_sp cpu in
  let ret = mem_read t sp lor (mem_read t ((sp + 1) land 0xffff) lsl 8) in
  Z80.set_sp cpu ((sp + 2) land 0xffff);
  (* An expanded slot 3 target also selects its sub-slot for the target's
     page, the page's own 2-bit field of the 0xFFFF register (see
     {!slot3_sub}), and the return puts it back. *)
  t.rst30_pending <- switch_page_slot t ~slot ~page:(target lsr 14) ~return_pc:ret :: t.rst30_pending;
  target

(* CALSLT as the DOS kernel serves it: {!serve_calslt}, with the callee's RET
   coming back through [slot_return_trap]. *)
let serve_dos1_calslt t =
  let slot = (Z80.dump_iy t.cpu lsr 8) land 0xff in
  let target = Z80.dump_ix t.cpu in
  let ret = return_through_trap t in
  let pending = switch_page_slot t ~slot ~page:(target lsr 14) ~return_pc:slot_return_trap in
  t.rst30_pending <- { pending with continue_at = Some ret } :: t.rst30_pending;
  target

(* The BIOS routines the DOS runs with page 0 on the BIOS *)
let bios_keyint = 0x0038
let bios_chget = 0x009f
let bios_chput = 0x00a2

(* Runs the BIOS routine at [entry] with page 0 on the BIOS. Its RET comes
   back through [slot_return_trap]. *)
let enter_bios_from_dos1 t entry =
  let ret = return_through_trap t in
  t.rst30_pending <-
    { return_pc = slot_return_trap; saved_ppi_a = t.ppi_a; saved_slot3 = None;
      continue_at = Some ret }
    :: t.rst30_pending;
  t.ppi_a <- t.ppi_a land 0xfc;
  Z80.set_pc t.cpu entry

(* ENASLT (BIOS 0x0024) served in OCaml for a caller of the warm-up replay
   that expects the BIOS in page 0 (#147). A = slot id (0x80 | sub << 2 |
   primary), H = an address in the page to switch. The primary slot is
   written to that page's field of 0xA8 and, for an expanded slot 3, the
   sub-slot to the page's field of 0xFFFF. Unlike an RST 30h call nothing is
   restored on return: the slot change is ENASLT's whole effect. *)
let serve_enaslt t =
  let cpu = t.cpu in
  let slot = Z80.dump_a cpu in
  let page = (Z80.dump_hl cpu lsr 14) land 3 in
  let shift = page * 2 in
  let sp = Z80.dump_sp cpu in
  let ret = mem_read t sp lor (mem_read t ((sp + 1) land 0xffff) lsl 8) in
  Z80.set_sp cpu ((sp + 2) land 0xffff);
  t.ppi_a <-
    (t.ppi_a land (lnot (3 lsl shift) land 0xff)) lor ((slot land 3) lsl shift);
  if slot land 0x80 <> 0 && slot land 3 = 3 && page <> 3 then
    t.slot3_sel <-
      (t.slot3_sel land lnot (3 lsl shift)) lor (((slot lsr 2) land 3) lsl shift);
  ret

(* The traps serve the disk BIOS unless a real interface ROM's own code
   does. *)
let traps_serve t =
  match t.disk_interface with
  | Real_interface _ -> false
  | No_interface | Hle_interface | Cart_interface -> true

(* Whether page 1 shows the stub, whose entries the page 1 traps serve: slot
   3-3, or for a format 12 or older machine slots 1 and 2 as then. *)
let stub_in_page1 t =
  let slot = (t.ppi_a lsr 2) land 3 in
  match t.disk_interface with
  | Hle_interface -> slot = 3 && slot3_sub t 1 = 3
  | Cart_interface -> slot = 1 || slot = 2
  | No_interface | Real_interface _ -> false

let serve_disk_trap t pc =
  if Bytes.length t.disk = 0 || not (traps_serve t) then false
  else if pc < 0x40 && dos1_planted t && List.mem_assoc pc dos1_vectors then false
  else if pc = dos1_rdslt && dos1_planted t then begin
    let slot = Z80.dump_a t.cpu and hl = Z80.dump_hl t.cpu in
    let v = with_slot_view t ~slot ~addr:hl (fun () -> mem_read t hl) in
    Z80.set_af t.cpu ((v lsl 8) lor (Z80.dump_f t.cpu land 0xff));
    return_from_vector t;
    true
  end
  else if pc = dos1_wrslt && dos1_planted t then begin
    let slot = Z80.dump_a t.cpu and hl = Z80.dump_hl t.cpu in
    let e = Z80.dump_de t.cpu land 0xff in
    with_slot_view t ~slot ~addr:hl (fun () -> mem_write t hl e);
    return_from_vector t;
    true
  end
  else if pc = dos1_calslt && dos1_planted t then begin
    Z80.set_pc t.cpu (serve_dos1_calslt t);
    true
  end
  else if pc = dos1_enaslt && dos1_planted t then begin
    Z80.set_pc t.cpu (serve_enaslt t);
    true
  end
  else if pc = dos1_chput && dos1_planted t then begin
    enter_bios_from_dos1 t bios_chput;
    true
  end
  else if pc = dos1_chget && dos1_planted t then begin
    enter_bios_from_dos1 t bios_chget;
    true
  end
  else if pc = disk_rst30_entry && t.ppi_a land 3 = 3 then begin
    Z80.set_pc t.cpu (serve_rst30 t);
    true
  end
  else if pc = 0x0024 && t.ppi_a land 3 = 3 && mem_read t 0x0024 = 0xff then begin
    (* ENASLT, only while nothing was ever planted at the vector. A kernel that
       owns page 0 (Sangokushi II) writes its own routine there and runs it
       (enaslt_ram_call_test); an untouched vector still holds the power-on
       fill, a RST 38h that would recurse forever. Europa Sensen's loader
       calls ENASLT(0, page 0) expecting the BIOS back in page 0. *)
    Z80.set_pc t.cpu (serve_enaslt t);
    true
  end
  else if pc = 0x001c && t.ppi_a land 3 = 3 then begin
    (* CALSLT: only reachable through empty page-0 RAM (the warm-up replay),
       never from real BIOS -- there page 0 is ROM and 0x001C runs natively. *)
    Z80.set_pc t.cpu (serve_calslt t);
    true
  end
  else if pc = 0x0014 && t.ppi_a land 3 = 3 && is_slot_id (Z80.dump_a t.cpu) then begin
    (* WRSLT: A = slot id, HL = address, E = byte. Rune Master 1's slot scan
       (c5ab, run before it loads its own kernel) tests every slot for RAM
       by writing the complement of what it read and reading it back, through
       CALL 0x000C / 0x0014. On the real machine page 0 is RAM then, and
       those two vectors are RDSLT and WRSLT copies the disk ROM's DOS
       kernel put there (openMSX: the writes at 0x0C and 0x14 come from
       pc 0x5A91 in the disk ROM). Slot 3-2 passes the test at 0x0000,
       0x1000, 0x2000 and 0x3000; the scan records it in c702..c705. A scan
       that finds no RAM leaves the page-1 slot at 0 and the kernel leaves
       for BASIC, which C-BIOS does not have: the boot restarts in a loop. *)
    let slot = Z80.dump_a t.cpu and hl = Z80.dump_hl t.cpu in
    let e = Z80.dump_de t.cpu land 0xff in
    with_slot_view t ~slot ~addr:hl (fun () -> mem_write t hl e);
    return_from_vector t;
    true
  end
  else if pc = 0x000c && t.ppi_a land 3 = 3 then begin
    (* sec3 커널(룬마스터)의 1바이트 읽기 벡터. 실기는 디스크 인터럽트
       핸들러가 A'(ex af,af') 로 읽은 바이트를 싣고 c1d4 의 얕은 복귀가
       그것을 넘긴다 — c713 을 세우는 그 인터럽트가 없는 HLE 에선 재귀가
       폭발한다(룬마스터 1 실측: 스택 오염 → ld (de),a 가 자기 코드에
       0xC7=RST0 을 심어 부트가 재시작). 등가: HL 이 가리키는 디스크
       바이트를 A 에 곧바로 실어 복귀시킨다 — 즉시-완료라 c44c 폴링
       관점에서 실기와 같다. 룬마스터 II 의 c1f5 사슬은 이 벡터를
       스스로 완주하므로 page0 에 jp 가 심겨 있지 않으면(=call 0000c 가
       NOP 미끄럼으로만 여기 올 수 있으면) 발동하지 않는다. *)
    (* The real vector (the kernel's c1f5) reads through the c70A work
       offset against the DTA buffer c728 (LD DE,0xC728 / LD HL,(0xC70A) /
       CALL c345) and never touches the caller's HL. The loader's marker
       scan sits ~600 bytes into the transferred sectors, past one sector,
       so when the offset drains the DTA refill it with the next sector --
       the c340 wrapper re-issues 0x2F the same way on real hardware.
       The vector's own tail advances the offset: LD BC,(0xC709) / ADD
       HL,BC / LD (0xC70A),HL -- and C709 is (re)computed per call from
       the caller's C (LD A,1 / CP C / JR C,+1 / LD A,C / LD (0xC709),A):
       1 when C>1, else C). Without the advance every call returns the
       same byte. *)
    let off = mem_read t 0xc70a lor (mem_read t 0xc70b lsl 8) in
    let slot_probe = Z80.dump_a t.cpu in
    if is_slot_id slot_probe then begin
      (* RDSLT: A = slot id, HL = address; the byte comes back in A. The
         other half of the slot scan WRSLT (0x0014) describes. *)
      let hl = Z80.dump_hl t.cpu in
      let v = with_slot_view t ~slot:slot_probe ~addr:hl (fun () -> mem_read t hl) in
      Z80.set_af t.cpu ((v lsl 8) lor Z80.dump_f t.cpu);
      return_from_vector t;
      true
    end
    else begin
    let buf = t.disk_dma in
    let v, off' =
      if off >= 512 && Bytes.length t.disk > 0 then begin
        (* refill: the next sector after the one last seeded at the DMA *)
        let cur = !disk_last_sector in
        disk_last_sector := cur + 1;
        disk_transfer t ~write:false ~sector:(cur + 1) ~count:1 ~addr:buf;
        mem_read t buf, off - 512
      end
      else (mem_read t ((buf + off) land 0xffff), off)
    in
    let caller_c = Z80.dump_bc t.cpu land 0xff in
    let incr = if caller_c > 1 then 1 else caller_c in
    mem_write t 0xc709 incr;
    let advanced = off' + incr in
    mem_write t 0xc70a (advanced land 0xff);
    mem_write t 0xc70b ((advanced lsr 8) land 0xff);
    Z80.set_af t.cpu ((v lsl 8) lor Z80.dump_f t.cpu);
    let sp = Z80.dump_sp t.cpu in
    let ret = mem_read t sp lor (mem_read t ((sp + 1) land 0xffff) lsl 8) in
    Z80.set_sp t.cpu ((sp + 2) land 0xffff);
    Z80.set_pc t.cpu ret;
    true
    end
  end
  else if t.ppi_a land 3 = 3
          && (match pc with
              | 0x009c | 0x009f | 0x00a2 | 0x0156 | 0x00d5 | 0x00d8 | 0x0141 -> true
              | _ -> false)
          && page0_byte_untouched t pc then begin
    (* BIOS fixed-page-0 vectors -- CHSNS 0x009C, CHGET 0x009F, CHPUT 0x00A2,
       and 0x0156 (task-1564): some disk kernels call them with a plain CALL
       instead of CALSLT/RST 30h, assuming page 0 still shows BIOS.
       Sangokushi II's DOS routes all four through one self-patching
       trampoline: each BDOS handler does `LD IX,<vector>; CALL 0xDB10`, and
       0xDB10 does `LD (0xDB20),IX` so its template `CALL 0x009C` at 0xDB1F
       executes with the handler's vector -- while page 0 is RAM. The CALL
       then executes RAM power-on garbage -- the openMSX (00 FF)* initial
       pattern, not zeros -- so every key-wait path stalls: CONST never sees
       a key, CONIN never reads one. The CHSNS-only trap was not enough --
       the game would hang one step later, inside CONIN's CHGET.
       Serve any of the four like an implicit CALSLT into slot 0, the only
       slot main_rom lives in: switch page 0 there and register the restore
       on the CALL's own return address, already on the stack -- unlike RST
       30h's inline descriptor, a plain CALL needs no target/slot to parse,
       so this just flips ppi_a and lets the step loop fetch the real BIOS
       opcode that is now at [pc] in the same cycle (no set_pc, no synthetic
       18 T-states). The one guard on the RAM content is that the byte at the
       vector is still a power-on fill ([page0_byte_untouched]): a fill byte
       is not an installed vector -- it is exactly the broken shape this trap
       exists for, and with page 0 deliberately mapped to RAM, a plain CALL to
       a fixed BIOS vector then has one meaning. Any other byte is the
       program's own code (Europa Sensen's bootstrap runs through 0x0156 as
       straight-line code), and it keeps running.

       SNSMAT 0x0141, GTSTCK 0x00D5 and GTTRIG 0x00D8 (ocaml-msx#51) join the
       same list: all three are fixed page-0 entries, and together they are the
       only BIOS paths that read keyboard matrix row 8 / the joystick bits
       behind it. A kernel's trampoline reaches them by the identical plain
       CALL, so serving them has the same single meaning as the four above.
       GTPAD 0x00DB and GTPDL 0x00DE are deliberately absent: C-BIOS's own
       bodies for them are stubs (src/main.asm:2415-2447), so routing there
       would swap power-on garbage for a stub answer and gain no input path.
       Whether a given title actually calls these is an observation, not an
       assumption -- turn on [set_bios_vector_log] to record (pc, return
       address) per served vector and read it back with [bios_vector_entries].
       GTTRIG's own body does not treat A=0 as the only keyboard case: 2362
       `cp 5` / 2363 `jr nc,gttrig_space` sends every A >= 5 down the spacebar
       path, so a caller that passes a larger number still lands on matrix row
       8, and the served answer has to cover that too. *)
    let sp = Z80.dump_sp t.cpu in
    let ret = mem_read t sp lor (mem_read t ((sp + 1) land 0xffff) lsl 8) in
    if !bios_vector_log then
      bios_vector_calls := (pc, ret, bios_vector_origin t ret) :: !bios_vector_calls;
    t.rst30_pending <-
      { return_pc = ret; saved_ppi_a = t.ppi_a; saved_slot3 = None; continue_at = None }
      :: t.rst30_pending;
    t.ppi_a <- t.ppi_a land 0xfc;
    false
  end
  else if pc >= 0x4000 && pc < 0x8000 && not (stub_in_page1 t) then false
  else if pc = disk_init_entry then begin
    if !disk_call_log then
      disk_calls := (pc, Z80.dump_a t.cpu, Z80.dump_bc t.cpu, Z80.dump_de t.cpu,
                     Z80.dump_hl t.cpu, Z80.dump_f t.cpu) :: !disk_calls;
    (* INIT: read the boot sector to 0xC000 and enter it at +0x1e with carry
       clear -- the boot code's first byte is RET NC, a check that the read
       succeeded. *)
    disk_transfer t ~write:false ~sector:0 ~count:1 ~addr:disk_boot_addr;
    (* A real disk ROM's boot procedure enables RAM in the low pages before it
       loads the DOS kernel. Do the same: pages 0 and 2 to slot 3 (the RAM
       mapper, sub 0 in the NMS8250 layout -- the pre-NMS code selected sub 2
       because that was RAM then). Page 0 holds the kernel at 0x0100; page 2
       holds its stack (the kernel sets SP=0x9000). Without RAM in page 2 the
       stack lands on the logo ROM and CALL/RET reads back garbage. *)
    t.ppi_a <- (t.ppi_a land 0xcc) lor 0x33;
    (* page0·2 를 슬롯3 의 RAM(정본 배치의 서브2) 으로: 0xFFFF 레지스터의
       해당 페이지 필드만 2 로 둔다(전 페이지를 한 값으로 두던 예전 관례는
       서브0 이 RAM 이던 배선의 것). *)
    t.slot3_sel <- (t.slot3_sel land 0xcc) lor 0x22;
    (* Enter the boot sector at +0x1e with carry SET: its first byte is RET NC,
       which the disk ROM uses to bail when the sector is not bootable. Carry
       set means "boot this", so the code runs instead of returning. *)
    Z80.set_af t.cpu ((0x00 lsl 8) lor 0x01) (* A=0 (drive 0), carry set *);
    Z80.set_pc t.cpu (disk_boot_addr + 0x1e);
    true
  end
  else if pc = disk_inienv_entry then begin
    (* INIENV, observation stub: just return. Measures how far the kernel
       gets before it needs what a real INIENV installs. *)
    let sp = Z80.dump_sp t.cpu in
    let ret = mem_read t sp lor (mem_read t (sp + 1) lsl 8) in
    Z80.set_sp t.cpu ((sp + 2) land 0xffff);
    Z80.set_pc t.cpu ret;
    true
  end
  else if pc = disk_dskio_entry then begin
    (* DSKIO: A=drive, B=sectors, C=media, DE=first sector, HL=addr, carry=write
       on entry. Success returns carry clear, B=0 remaining; then RET. *)
    let a = Z80.dump_a t.cpu in
    let f = Z80.dump_f t.cpu in
    let write = f land 0x01 <> 0 in
    let count = (Z80.dump_bc t.cpu lsr 8) land 0xff in
    let sector = Z80.dump_de t.cpu in
    let addr = Z80.dump_hl t.cpu in
    if !disk_call_log then
      disk_calls := (pc, a, Z80.dump_bc t.cpu, sector, addr, f) :: !disk_calls;
    disk_transfer t ~write ~sector ~count ~addr;
    Z80.set_af t.cpu ((a lsl 8) lor (f land 0xfe)) (* carry clear = success *);
    Z80.set_bc t.cpu (Z80.dump_bc t.cpu land 0x00ff) (* B=0 remaining *);
    let sp = Z80.dump_sp t.cpu in
    let ret = mem_read t sp lor (mem_read t (sp + 1) lsl 8) in
    Z80.set_sp t.cpu ((sp + 2) land 0xffff);
    Z80.set_pc t.cpu ret;
    true
  end
  else if pc = disk_bdos_entry || (pc = dos1_bdos && dos1_planted t) then begin
    (* MSX DISK-BASIC system call (C = function). The file-load path the boot
       uses is served against the FAT12 image; per-file state lives in
       [bdos_files] keyed by the FCB address. A=0 success, A=0xFF failure --
       the boot does INC A / JR Z, so 0 continues and 0xFF branches to its
       error path. _RDBLK reads from the FCB's random-record field and
       advances it, the way a real MSX-DOS leaves it for the next call --
       Sangokushi II's loader issues 27 back-to-back _RDBLK calls this way. *)
    let c = Z80.dump_bc t.cpu land 0xff in
    let de = Z80.dump_de t.cpu in
    let fcb i = mem_read t ((de + i) land 0xffff) in
    bdos_call_counts.(c) <- bdos_call_counts.(c) + 1;
    if !disk_call_log then
      disk_calls := (pc, c, Z80.dump_bc t.cpu, de, Z80.dump_hl t.cpu, Z80.dump_f t.cpu)
                    :: !disk_calls;
    let dos1_entry = pc = dos1_bdos in
    let console_stub =
      if not dos1_entry then None
      else if c = 0x02 || (c = 0x06 && de land 0xff <> 0xff) then Some dos1_conout_stub
      else if c = 0x09 then Some dos1_strout_stub
      else if c = 0x01 then Some dos1_conin_stub
      else if c = 0x0a then Some dos1_linein_stub
      else None
    in
    match console_stub with
    | Some stub ->
      (* _CONIN, _BUFIN, _CONOUT, _DIRIO output and _STROUT go through the BIOS;
         the stub returns to the caller itself. *)
      Z80.set_pc t.cpu stub;
      true
    | None ->
    let a =
      match c with
      | 0x06 ->
        (* _DIRIO: console in/out. No console -- an input poll (E=0xFF) gets
           "no character ready" (A=0), output is consumed. *)
        0x00
      | 0x07 ->
        (* _DIRIN: direct console input. Served non-blockingly from the
           keyboard matrix: the space bar (row 8, bit 0) reports its ASCII
           code while held, nothing held reads A=0. What a "press any key"
           loader needs -- without it every poll fails (0xFF) and the loader
           restarts its boot loop forever (Rune Master II does exactly
           this). *)
        (if t.keys.((8 * 8) + 0) then 0x20 else 0x00)
      | 0x09 ->
        (* _STROUT: print a '$'-terminated string -- consumed, no console. *)
        0x00
      | 0x0f -> (
        let name = String.init 11 (fun i -> Char.chr (fcb (1 + i))) in
        match fat12_open t name with
        | Some data ->
          if !disk_call_log then
            Printf.eprintf "BDOS open '%s' -> %d bytes\n%!" name (Bytes.length data);
          Hashtbl.replace t.bdos_files de (data, 0);
          let sz = Bytes.length data in
          mem_write t ((de + 0x10) land 0xffff) (sz land 0xff);
          mem_write t ((de + 0x11) land 0xffff) ((sz lsr 8) land 0xff);
          mem_write t ((de + 0x12) land 0xffff) ((sz lsr 16) land 0xff);
          mem_write t ((de + 0x13) land 0xffff) ((sz lsr 24) land 0xff);
          0x00
        | None ->
          if !disk_call_log then Printf.eprintf "BDOS open '%s' -> NOT FOUND\n%!" name;
          0xff)
      | 0x16 -> (
        let name = String.init 11 (fun i -> Char.chr (fcb (1 + i))) in
        if fcb 0 > 1 then 0xff
        else
          let validated = Disk_fat12.validate_writable_file ~image:t.disk ~name in
          let existing = if Result.is_ok validated && fcb 0x0c <> 0 then fat12_open t name else None in
          let result = match validated, existing with
            | Error error, _ -> Error error
            | Ok (), Some data -> Ok (t.disk, data)
            | Ok (), None -> Result.map (fun disk -> disk, Bytes.empty)
                (Disk_fat12.put_file ~image:t.disk ~name ~data:Bytes.empty) in
          match result with
          | Error _ -> 0xff
          | Ok (disk, data) ->
            hle_wrote_disk t disk;
            Hashtbl.replace t.bdos_files de (data, 0);
            let extent = fcb 0x0c in
            for i = 0x0c to 0x24 do mem_write t ((de + i) land 0xffff) 0 done;
            mem_write t ((de + 0x0c) land 0xffff) extent;
            mem_write t ((de + 0x0e) land 0xffff) 128;
            for i = 0 to 3 do
              mem_write t ((de + 0x10 + i) land 0xffff) ((Bytes.length data lsr (8 * i)) land 255)
            done;
            0x00)
      | 0x26 -> (
        let name = String.init 11 (fun i -> Char.chr (fcb (1 + i))) in
        let current = if Hashtbl.mem t.bdos_files de
          && Result.is_ok (Disk_fat12.validate_writable_file ~image:t.disk ~name)
          then fat12_open t name else None in
        match current with
        | None -> 0x01
        | Some data ->
          let size = fcb 0x0e lor (fcb 0x0f lsl 8) in
          let record = fcb 0x21 lor (fcb 0x22 lsl 8) lor (fcb 0x23 lsl 16)
            lor (if size < 64 then fcb 0x24 lsl 24 else 0) in
          let count = Z80.dump_hl t.cpu in
          let start = record * size and amount = count * size in
          let length = if count = 0 then start else max (Bytes.length data) (start + amount) in
          if size = 0 || amount > 65536 || length > Bytes.length t.disk || fcb 0 > 1 then 0x01
          else
            let updated = Bytes.make length '\000' in
            Bytes.blit data 0 updated 0 (min length (Bytes.length data));
            for i = 0 to amount - 1 do
              Bytes.set updated (start + i) (Char.chr (mem_read t ((t.disk_dma + i) land 0xffff)))
            done;
            let name = String.init 11 (fun i -> Char.chr (fcb (1 + i))) in
            match Disk_fat12.put_file ~image:t.disk ~name ~data:updated with
            | Error _ -> 0x01
            | Ok disk ->
              hle_wrote_disk t disk;
              Hashtbl.replace t.bdos_files de (updated, start + amount);
              for i = 0 to (if size < 64 then 3 else 2) do
                mem_write t ((de + 0x21 + i) land 0xffff) (((record + count) lsr (8 * i)) land 255)
              done;
              for i = 0 to 3 do
                mem_write t ((de + 0x10 + i) land 0xffff) ((length lsr (8 * i)) land 255)
              done;
              0x00)
      | 0x10 ->
        (* _CLOSE: drop the server-side file state. *)
        Hashtbl.remove t.bdos_files de;
        0x00
      | 0x14 -> (
        (* _RDSEQ: one record (FCB+0x0E, default 128) from the sequential
           position to the DMA address. A=1 on end-of-file, the CP/M code. *)
        match Hashtbl.find_opt t.bdos_files de with
        | None -> 0xff
        | Some (data, pos) ->
          let rec_size =
            let r = fcb 0x0e lor (fcb 0x0f lsl 8) in
            if r = 0 then 128 else r
          in
          let take = min rec_size (Bytes.length data - pos) in
          if take <= 0 then 1
          else begin
            for i = 0 to take - 1 do
              mem_write t ((t.disk_dma + i) land 0xffff)
                (Char.code (Bytes.get data (pos + i)))
            done;
            Hashtbl.replace t.bdos_files de (data, pos + take);
            0x00
          end)
      | 0x1a ->
        t.disk_dma <- de;
        0x00
      | 0x01 -> (
        (* _CONIN: KEYBUF 링(0xFBF0 40바이트)에서 한 문자 pop — C-BIOS
           KEYINT 가 키 스캔으로 push 한 것. PUTPNT 0xF3F8 / GETPNT
           0xF3FA 값은 버퍼의 페이지 내 오프셋(0xF0+인덱스, 실측) —
           비었으면 0xFF(커널의 재시도 코드). *)
        let putp = mem_read t 0xf3f8 and getp = mem_read t 0xf3fa in
        if getp = putp then 0xff
        else begin
          let idx = getp - 0xf0 in
          let c = mem_read t (0xfbf0 + idx) in
          let next = 0xf0 + ((idx + 1) mod 40) in
          mem_write t 0xf3fa next;
          c
        end)
      | 0x0d ->
        (* Disk reset: default drive A, DMA back to 0x0080. *)
        t.disk_dma <- 0x0080;
        0x00
      | 0x19 ->
        (* Default drive: A. *)
        0x00
      | 0x1b when Bytes.length t.disk > 0 ->
        (* Disk information (MSX-DOS specific). A=sectors/cluster, BC=sector
           size, DE=clusters+1, IX=DPB address, IY=FAT in memory. The FAT copy
           and DPB live above the boot sector image: FAT @ 0xC800 (one FAT),
           DPB right after it -- what a real disk ROM installs for the boot
           loader to parse. *)
        let fs = fat12_of t in
        let fat_bytes = fs.sec_per_fat * fs.bytes_per_sec in
        let fat_addr = 0xc800 in
        let dpb = fat_addr + fat_bytes in
        let w off v =
          mem_write t (dpb + off) (v land 0xff);
          mem_write t (dpb + off + 1) ((v lsr 8) land 0xff)
        in
        for i = 0 to fat_bytes - 1 do
          mem_write t (fat_addr + i)
            (dsk_u8 t ((fs.fat_start_sec * fs.bytes_per_sec) + i))
        done;
        let clusters = (dsk_u16 t 0x13 - fs.data_start_sec) / fs.sec_per_clus in
        mem_write t dpb 0; (* drive A *)
        mem_write t (dpb + 1) (dsk_u8 t 0x15); (* media ID *)
        w 2 fs.bytes_per_sec;
        mem_write t (dpb + 4) ((fs.bytes_per_sec / 32) - 1); (* dir mask *)
        mem_write t (dpb + 5) (ilog2 (fs.bytes_per_sec / 32));
        mem_write t (dpb + 6) (fs.sec_per_clus - 1); (* cluster mask *)
        mem_write t (dpb + 7) (ilog2 fs.sec_per_clus);
        w 8 fs.fat_start_sec; (* top sector of FAT *)
        mem_write t (dpb + 10) (dsk_u8 t 0x10); (* number of FATs *)
        mem_write t (dpb + 11) fs.root_entries;
        w 12 fs.data_start_sec; (* top sector of data area *)
        w 14 (clusters + 1);
        mem_write t (dpb + 16) fs.sec_per_fat;
        w 17 fs.root_start_sec;
        w 19 fat_addr; (* FAT address in memory *)
        Z80.set_bc t.cpu fs.bytes_per_sec;
        Z80.set_de t.cpu (clusters + 1);
        Z80.set_ix t.cpu dpb;
        Z80.set_iy t.cpu fat_addr;
        fs.sec_per_clus
      | 0x2f when Bytes.length t.disk > 0 ->
        (* Absolute logical-sector read: DE=first sector, H=count, L=drive.
           The .dsk is a raw image, so a logical sector IS a file sector. *)
        let sector = Z80.dump_de t.cpu in
        let count = (Z80.dump_hl t.cpu lsr 8) land 0xff in
        disk_transfer t ~write:false ~sector ~count ~addr:t.disk_dma;
        (* The kernel's byte reader drains the DTA buffer through the c70A
           offset (see the 0x000C serving). The real kernel never resets
           c70A on a sector transfer -- it is the stream pointer of the
           open(c25E)/skip(c245)/vector(c1f5) trio -- so zeroing it here
           (an artifact of the refill design) pinned the slot-probe walk's
           reads at offset 0-0x12 of page 0 forever; without the reset the
           walk's reads advance and reach page 0's untouched tail (the
           power-on 00 FF pattern), which is exactly the complement-pair
           fingerprint the c611 scan accepts. Keep the refill seed only. *)
        disk_last_sector := sector;
        (* A 2nd-stage loader that is a customised MSX-DOS kernel (Rune Master's
           sector 3) rides a jp table at its head -- entries 3 bytes apart --
           that belongs in page 0: the DOS kernel's primitive vectors
           (0x000C = its sector-read entry, 0x001C = CALSLT trampoline,
           0x0024 = slot-id arithmetic). The table length varies by game (20
           entries in Rune Master, 24 in Rune Master II), so plant as many
           consecutive entries as the data actually has. A real boot leaves
           those installed in page 0 RAM; our replay never installs them, so
           the loader's first CALL 0x000C slides into empty RAM and dies. *)
        let jp_table = ref true in
        for k = 0 to 2 do
          if mem_read t ((t.disk_dma + (3 * k)) land 0xffff) <> 0xc3 then
            jp_table := false
        done;
        let len = ref 0 in
        while !len < 0xc0 && mem_read t ((t.disk_dma + !len) land 0xffff) = 0xc3 do
          len := !len + 3
        done;
        (* Rune Master 1's header mixes data entries into the table (0x09
           jumps into game code at 0x5EC3, 0x0C is JP NZ -- falling through
           to the 0x0F entry when Z), so "every byte is a jp" rejects it and
           page 0 stays empty. The first three entries being jp is enough
           evidence; copy the whole 0x3F header so the data entries sit in
           page 0 exactly where a real boot leaves them. *)
        if !jp_table && !len >= 9 then begin
          let n = max !len 0x3f in
          if !disk_call_log then
            Printf.eprintf "BDOS 2F: planting page0 vectors from %04x (%d bytes)\n%!"
              t.disk_dma n;
          for i = 0 to n - 1 do
            mem_write t i (mem_read t ((t.disk_dma + i) land 0xffff))
          done;
        end;
        0x00
      | 0x27 -> (
        (* The FCB an open filled in is data the program owns: COMMAND.COM
           opens the directory entry a search left in its DTA, copies the
           FCB and reads through the copy. So a block read finds its file by
           the name inside the FCB when this address was never opened. *)
        let by_address = Hashtbl.find_opt t.bdos_files de in
        let opened =
          match by_address with
          | Some _ -> by_address
          | None ->
            let name = String.init 11 (fun i -> Char.chr (fcb (1 + i))) in
            Option.map (fun data -> (data, 0)) (fat12_open t name)
        in
        match opened with
        | None -> 0xff
        | Some (data, _) ->
          let configured_size = fcb 0x0e lor (fcb 0x0f lsl 8) in
          let size = if configured_size = 0 then 128 else configured_size in
          let record = fcb 0x21 lor (fcb 0x22 lsl 8) lor (fcb 0x23 lsl 16)
            lor (if size < 64 then fcb 0x24 lsl 24 else 0) in
          let count = Z80.dump_hl t.cpu in
          let start = record * size and want = count * size in
          if size = 0 || want > 65536 then (Z80.set_hl t.cpu 0; 0x01)
          else
            let available = max 0 (Bytes.length data - start) in
            let amount = min want available in
            let records = (amount + size - 1) / size in
            for i = 0 to records * size - 1 do
              let byte = if i < amount then Char.code (Bytes.get data (start + i)) else 0 in
              mem_write t ((t.disk_dma + i) land 0xffff) byte
            done;
            for i = 0 to (if size < 64 then 3 else 2) do
              mem_write t ((de + 0x21 + i) land 0xffff) (((record + records) lsr (8 * i)) land 255)
            done;
            Hashtbl.replace t.bdos_files de (data, start + amount);
            Z80.set_hl t.cpu records;
            if records < count then 0x01 else 0x00)
      | 0x02 ->
        (* _CONOUT: no console; the character comes back in A. *)
        de land 0xff
      | 0x0e ->
        (* _SELDSK: the drive count. The image is the only drive. *)
        0x01
      | 0x12 when not dos1_entry -> 0xff
      | 0x11 | 0x12 ->
        (* _SFIRST / _SNEXT: the next root entry matching the FCB's name
           ('?' = any byte). The DTA gets the drive number (1 = A:) and the
           32-byte entry, the shape COMMAND.COM then opens a file from. A
           DOS 1 search continues after the entries already returned, counted
           at [dos1_search_count]. *)
        let pattern = String.init 11 (fun i -> Char.chr (fcb (1 + i))) in
        let returned =
          if c = 0x12 then mem_read t dos1_search_count lor (mem_read t (dos1_search_count + 1) lsl 8)
          else 0
        in
        (match List.nth_opt (fat12_search t (fat12_of t) pattern) returned with
         | None -> 0xff
         | Some e ->
           mem_write t t.disk_dma 0x01;
           for i = 0 to 31 do
             mem_write t ((t.disk_dma + 1 + i) land 0xffff) (dsk_u8 t (e + i))
           done;
           if dos1_entry then begin
             mem_write t dos1_search_count ((returned + 1) land 0xff);
             mem_write t (dos1_search_count + 1) (((returned + 1) lsr 8) land 0xff)
           end;
           0x00)
      | _ -> 0xff
    in
    if c = 0x16 then Z80.set_hl t.cpu ((Z80.dump_hl t.cpu land 0xff00) lor a);
    Z80.set_af t.cpu ((a lsl 8) lor (Z80.dump_f t.cpu land 0xff));
    let sp = Z80.dump_sp t.cpu in
    let ret = mem_read t sp lor (mem_read t (sp + 1) lsl 8) in
    Z80.set_sp t.cpu ((sp + 2) land 0xffff);
    Z80.set_pc t.cpu ret;
    true
  end
  else if pc = 0x0100 && t.ppi_a land 3 = 3 && dos1_kernel_image t && dos1_start t ~cold:true then
    true
  else if pc = dos1_warm_boot && dos1_planted t then dos1_start t ~cold:false
  else if pc = dos1_irq && dos1_planted t then begin
    (* The interrupt stub of the DOS: run the BIOS interrupt routine with
       page 0 on the BIOS, and put the slots back where the interrupted code
       returns -- the way the fixed BIOS vectors are served. *)
    enter_bios_from_dos1 t bios_keyint;
    false
  end
  else if disk_entry_pc pc then begin
    serve_disk_entry t pc;
    true
  end
  else false

(* Serviced in the step loop before the opcode at [pc] runs. Returns true when
   the trap moved the CPU state on: [pc] is a disk BIOS entry it handled, or
   [slot_return_trap]. *)
let disk_trap t pc =
  let continue_at =
    match t.rst30_pending with
    | { return_pc; saved_ppi_a; saved_slot3; continue_at } :: rest when pc = return_pc ->
      (* 인터슬롯 대상이 복귀했다 — 슬롯 배선을 되돌리고 실행 계속. *)
      t.rst30_pending <- rest;
      t.ppi_a <- saved_ppi_a;
      Option.iter (fun s -> t.slot3_sel <- s) saved_slot3;
      continue_at
    | _ -> None
  in
  match continue_at with
  | Some at ->
    Z80.set_pc t.cpu at;
    true
  | None -> serve_disk_trap t pc

let set_key t k ~pressed =
  let set_matrix row bit = t.keys.((row * 8) + bit) <- pressed in
  let set_joy bit =
    t.joy1 <- (if pressed then t.joy1 land lnot (1 lsl bit) else t.joy1 lor (1 lsl bit))
  in
  match key_target k with
  | Matrix (row, bit) ->
    set_matrix row bit;
    true
  | Joy1_bit bit ->
    set_joy bit;
    true
  | Matrix_joy ((row, bit), joy) ->
    set_matrix row bit;
    set_joy joy;
    true
  | Unmapped -> false

let port_in t port = port_read t ~at:0 port
let port_out t port v = port_write t ~at:0 port v

let ldirvm_log = ref false
let ldirvm_calls = ref []
let pc_hist_on = ref false
let trace_from : (int * int) option ref = ref None
let trace_remaining = ref 0
let watch_enter : (int * int) option ref = ref None
let pc_hist = Array.make 256 0

(* A disk BIOS entry served in OCaml stands in for a call's worth of
   cycles. *)
let trap_cycles = 18

let step t ~frames =
  for _ = 1 to frames do
    (* A frame ends where the VDP's frame does: the cycles the last
       instruction ran past the boundary come off the next frame, so N
       frames are N * 59736 cycles (71364 each while R#9 bit 1 is set, PAL)
       and not N * (59736 + overshoot). The CPU T-state count and the VDP
       position are both in the save state. *)
    let frame_end = Z80.t_states t.cpu + Vdp.cycles_to_frame_end t.vdp in
    while Z80.t_states t.cpu < frame_end do
      (* 인터럽트 선은 VDP 만: NMS8250(PhilipsFDC) 의 WD2793 INTRQ/DRQ 는
         Z80 인터럽트 선에 연결되지 않는다(openMSX PhilipsFDC 정본 주석:
         "Drive control IRQ and DRQ lines are not connected to Z80
         interrupt request") — 0x7FFF 상태 비트(!INTRQ/!DRQ) 폴링 전용.
         INTRQ 를 INT 선에 얹던 옛 배선은 page1=3-3 + 스택이 창(0x7FF8-0x7FFF
         미러)에 걸친 KEYINT 침입에서 오염 PUSH 가 발행한 RESTORE 가 intr
         를 올리고 그 intr 가 재진입을 부르는 자기유지 폭풍의 연료가 됐다
         (실측 09-11: 64명령 안에 KEYINT 2.5바퀴, PUSH12/POP12 가 FDC 창을
         유린). INTRQ 는 0x7FFF 의 폴링 비트로만 보인다. *)
      (* An MSX-AUDIO's Y8950 drives the same line (the cartridge's /INT
         pin): low from the T-state a timer or ADPCM flag it does not mask
         is set. *)
      let vdp_irq = Vdp.int_active t.vdp in
      let y8950_irq =
        match t.y8950 with
        | Some y -> Z80.t_states t.cpu >= Y8950.irq_from y
        | None -> false
      in
      (* So does a Moonsound's YMF278B, from its FM part's timers. *)
      let moonsound_irq =
        match t.moonsound with
        | Some s -> Z80.t_states t.cpu >= Moonsound.irq_from s
        | None -> false
      in
      let irq_used = if vdp_irq || y8950_irq || moonsound_irq then Z80.interrupt t.cpu else 0 in
      (* The acknowledge comes before the instruction: port cycles count
         from the instruction start. *)
      if irq_used > 0 then begin
        if vdp_irq then Vdp.interrupt_accepted t.vdp;
        Vdp.advance t.vdp ~cycles:irq_used
      end;
      let pc0 = Z80.dump_pc t.cpu in
      (match !trace_from with
       | Some (target, n) when pc0 = target && !trace_remaining = 0 ->
         trace_remaining := n
       | _ -> ());
      if !trace_remaining > 0 then begin
        decr trace_remaining;
        Printf.eprintf "t %04x af=%04x bc=%04x de=%04x hl=%04x sp=%04x ppi=%02x\n%!"
          pc0
          (((Z80.dump_a t.cpu) lsl 8) lor Z80.dump_f t.cpu)
          (Z80.dump_bc t.cpu) (Z80.dump_de t.cpu) (Z80.dump_hl t.cpu)
          (Z80.dump_sp t.cpu) t.ppi_a
      end;
      let pc = Z80.dump_pc t.cpu in
      ring.(!ri land 63) <- pc;
      incr ri;
      (match !watch_enter with
       | Some (lo, hi) when pc >= lo && pc < hi ->
         watch_enter := None;
         Printf.eprintf "== entered %04x-%04x at #%d; prev steps:\n%!" lo hi
           !instr_count;
         for k = max 0 (!ri - 40) to !ri - 1 do
           Printf.eprintf "r %04x\n%!" ring.(k land 63)
         done
       | _ -> ());
      if !pc_hist_on then begin
        let i = pc lsr 8 in
        pc_hist.(i) <- pc_hist.(i) + 1
      end;
      if !ldirvm_log && Z80.dump_pc t.cpu = 0x005C then
        ldirvm_calls :=
          (Z80.dump_hl t.cpu, Z80.dump_de t.cpu, Z80.dump_bc t.cpu)
          :: !ldirvm_calls;
      (* A disk BIOS entry is served in OCaml (HLE), not by fetching the ROM's
         opcode there; the trap moves PC on, so charge a nominal call's cycles. *)
      let used =
        if disk_trap t pc then begin
          Z80.charge t.cpu trap_cycles;
          trap_cycles
        end
        else Z80.step t.cpu
      in
      incr instr_count;
      Vdp.advance t.vdp ~cycles:(used - t.vdp_ahead);
      t.vdp_ahead <- 0
    done;
    t.frames <- t.frames + 1
  done

let frame_number t = t.frames

let start_audio t ~rate =
  let music = if t.msx_music then Some t.opll else None in
  let scc = Option.map (fun w -> (t.scc, w)) (scc_weight t.cart_mapper) in
  let fmpac = fmpac_for_audio t in
  let now = Z80.t_states t.cpu in
  let y8950 = y8950_for_audio t ~at:now in
  let moonsound = Option.map moonsound_for_audio t.moonsound in
  t.audio <-
    Some
      (Msx_audio.create ?music ?fmpac ?y8950 ?scc ?moonsound ~dac:t.cart_dac ~rate ~now
         ~psg:t.psg ~click:(key_click t) ())

let take_audio t =
  match t.audio with
  | None -> None
  | Some a ->
    Msx_audio.render a ~until:(Z80.t_states t.cpu);
    Some (Msx_audio.take a)

let audio_clipped t = Option.map Msx_audio.clipped t.audio
let wav_header = Msx_audio.wav_header
let set_rtc_time t time = Rtc.set_time t.rtc ~cycle:(Z80.t_states t.cpu) time
let dump_pc t = Z80.dump_pc t.cpu

let screen_text t =
  let v = t.vdp in
  let r = Vdp.regs v in
  let text = (r.(1) land 0x10) <> 0 in
  let cols = if text then 40 else 32 in
  let nt = ((r.(2) land 0x1f) lsl 10) in
  let b = Buffer.create 512 in
  for row = 0 to 23 do
    for col = 0 to cols - 1 do
      let c = Char.code (Bytes.get (Vdp.vram v) ((nt + row * cols + col) land 0x1ffff)) in
      Buffer.add_char b
        (if c >= 32 && c < 127 then Char.chr c
         else if c = 0 then ' '
         else if c >= 0x41 && c <= 0x5a then Char.chr (c + 32)
         else '.')
    done;
    Buffer.add_char b '\n'
  done;
  Buffer.contents b

let vdp_write_log t = Vdp.write_log t.vdp

let vram_hex t from len =
  let b = Vdp.vram t.vdp in
  for row = 0 to (len - 1) / 16 do
    Printf.eprintf "%05x:" (from + row * 16);
    for i = 0 to 15 do
      Printf.eprintf " %02x"
        (Char.code (Bytes.get b ((from + row * 16 + i) land 0x1ffff)))
    done;
    Printf.eprintf "\n%!"
  done

(* RAM hex 덤프 — 페이지0 가 슬롯3(RAM) 로 스왑된 게임 코드를 읽는다.
   page0 에 보이는 세그먼트는 매퍼(mapper.(0)) 가 고른다. *)
let ram_hex t from len =
  let base = ram_offset t 0 0 in
  for row = 0 to (len - 1) / 16 do
    Printf.eprintf "ram %04x:" (from + row * 16);
    for i = 0 to 15 do
      let a = base + ((from + row * 16 + i) land 0x3fff) in
      Printf.eprintf " %02x" (Char.code (Bytes.get t.ram a))
    done
  done;
  Printf.eprintf "\n%!"

let set_ldirvm_log b = ldirvm_log := b

let set_watch_mem addrs =
  watch_mem_addrs := addrs;
  watch_mem_log := [];
  watch_mem_on := true

let watch_mem_entries () = List.rev !watch_mem_log
let set_pc_hist b = pc_hist_on := b
let set_watch_enter lo hi = watch_enter := Some (lo, hi)
let set_trace_from pc n = trace_from := Some (pc, n)
let pc_histogram () = Array.copy pc_hist

let ldirvm_log_calls () = List.rev !ldirvm_calls

let tx_state t = Vdp.tx_state t.vdp
let cmd_history t = Vdp.cmd_history t.vdp
let vdp_status0 t = Vdp.status0 t.vdp
let vdp_line t = Vdp.line_now t.vdp
let vdp_irq_active t = Vdp.int_active t.vdp
let cpu_halted t = Z80.halted t.cpu
let cpu_iff1 t = Z80.dump_iff1 t.cpu
let vdp_regs t = Vdp.regs t.vdp
let ppi_a t = t.ppi_a
let slot3_sel t = t.slot3_sel
let cart_mapper t = t.cart_mapper

let debug_dump t =
  let v = t.vdp in
  let nz = ref 0 in
  Bytes.iter (fun c -> if c <> '\000' then incr nz) (Vdp.vram v);
  let blocks =
    String.concat " "
      (List.init 16 (fun b ->
         let c = ref 0 in
         for i = b * 0x400 to b * 0x400 + 0x3ff do
           if Bytes.get (Vdp.vram v) i <> '\000' then incr c
         done;
         if !c > 0 then Printf.sprintf "%x:%d" (b * 0x400) !c else ""))
  in
  Printf.eprintf
    "ppi_a=%02x slot3=%02x mapper=%d,%d,%d,%d (writes %d,%d,%d,%d)\n%!"
    t.ppi_a t.slot3_sel
    t.mapper.(0) t.mapper.(1) t.mapper.(2) t.mapper.(3)
    mapper_writes.(0) mapper_writes.(1) mapper_writes.(2) mapper_writes.(3);
  Printf.eprintf "vram_nz=%d regs=%s\nblocks=%s\n%!"
    !nz
    (String.concat " "
       (List.init 8 (fun i -> Printf.sprintf "R%d=%02x" i (Vdp.regs v).(i))))
    blocks

let frame_dims t = Vdp.frame_dims t.vdp

let frame_rgb t = Vdp.frame_rgb t.vdp

(* The mappers the saves of the section "cartridge" and of formats 1-18 number *)
let mapper_of_code = function
  | 0 -> Plain (Mirrored Header)
  | 1 -> Konami | 2 -> Konami_scc | 3 -> Ascii8 | 4 -> Ascii16 | 5 -> Ascii8_sram Koei
  | 6 -> Ram64 | 7 -> Neo8 | 8 -> Neo16 | 9 -> Scc_cart
  | 10 -> Scc_plus Snatcher | 11 -> Scc_plus Sd_snatcher | 12 -> Scc_plus Expanded
  | _ -> State_codec.fail "invalid cartridge mapper"

(* The sound cartridges' codes 9-12 came with format 11. *)
let max_mapper_code r = if State_codec.version r >= 11 then 12 else 8

(* The slot 1 cartridge's tag in a v12 state. *)
let slot1_empty = 0
let slot1_pac = 1
let slot1_fmpac = 2
let slot1_msx_audio = 3  (* format 16 *)

(* Format 13's disk interface tags. *)
let interface_none = 0
let interface_hle = 1
let interface_real = 2
let interface_cart = 3

(* --- Saved state --------------------------------------------------------

   A state is named sections (State_section). [write_section] and
   [read_section] name every section, so one that is added is written and
   read or the build stops. The readers named after what they read are
   shared with [restore_positional], whose formats 1-18 are frozen: a
   layout that changes takes a new section and a new reader. *)

let write_memory t w =
  List.iter (State_codec.put_bytes w) [ t.ram; t.main_rom; t.logo_rom; t.sub_rom ];
  State_codec.put_int_array w t.mapper;
  State_codec.put_int w t.slot3_sel

(* A machine with the saved RAM and built-in ROMs, all else as at power-on *)
let read_machine r =
  let ram = State_codec.get_bytes r in
  (* Current mapper exposes 6 bank bits, 16K each. *)
  let ram_size = Bytes.length ram in
  if ram_size < 65536 || ram_size > 64 * 16384 || ram_size mod 16384 <> 0 then
    State_codec.fail "invalid RAM size";
  let main = State_codec.get_bytes r in
  let logo = State_codec.get_bytes r in
  let sub = State_codec.get_bytes r in
  let t = create ~machine:{ram_kb = ram_size / 1024; vram_kb = 128;
      roms = List.map Bytes.to_string [main; logo; sub]} in
  Bytes.blit ram 0 t.ram 0 ram_size;
  t

let read_mapper t r = State_codec.fill_int_array r ~min:0 ~max:63 t.mapper
let read_slot3_sel t r = t.slot3_sel <- State_codec.get_int r ~min:0 ~max:255

let read_memory r =
  let t = read_machine r in
  read_mapper t r;
  read_slot3_sel t r;
  t

let write_cartridge t w =
  State_codec.put_bytes w t.cart;
  State_codec.put_bytes w t.cart_sram;
  State_codec.put_bytes w (Bytes.of_string (mapper_name t.cart_mapper));
  State_codec.put_int_array w t.cart_banks;
  State_codec.put_int w t.cart_sram_bit

let read_cart_bytes t r =
  t.cart <- State_codec.get_bytes r;
  t.cart_sram <- State_codec.get_bytes r

let set_cart_mapper t mapper =
  set_cart t mapper t.cart;
  if Bytes.length t.cart_sram <> cart_sram_size mapper then
    State_codec.fail "invalid cartridge SRAM size";
  (match mapper with
   | Scc_plus kind ->
     if Bytes.length t.cart <> Scc_plus.ram_size kind then
       State_codec.fail "invalid SCC+ cartridge RAM size"
   | Scc_cart -> if Bytes.length t.cart <> 0 then State_codec.fail "the SCC cartridge has no ROM"
   | Plain _ | Konami | Konami_scc | Ascii8 | Ascii16 | Ascii8_sram _ | Ascii16_sram _ | Generic8
   | Generic16 | R_type | Harry_fox | Cross_blaim | Wonder_kid | Super_lode_runner | Majutsushi
   | Neo8 | Neo16 | Ram64 -> ());
  if t.cart_mapper = Ram64 && Bytes.length t.cart <> ram_cart_bytes then
    State_codec.fail "invalid RAM cartridge size"

let read_cart_mapper_code t r =
  let code = State_codec.get_int r ~min:0 ~max:12 in
  if code > max_mapper_code r then
    State_codec.fail
      (Printf.sprintf "cartridge mapper %d is not in format %d" code (State_codec.version r));
  set_cart_mapper t (mapper_of_code code)

let read_cart_mapper_name t r =
  let name = Bytes.to_string (State_codec.get_bytes r) in
  match List.find_opt (fun mapper -> String.equal (mapper_name mapper) name) mappers with
  | Some mapper -> set_cart_mapper t mapper
  | None -> State_codec.fail (Printf.sprintf "cartridge mapper %S; this build does not know it" name)

let read_cart_banks t r ~first ~last =
  for i = first to last do t.cart_banks.(i) <- State_codec.get_int r ~min:0 ~max:neo_bank_max done

let read_cart_sram_bit t r = t.cart_sram_bit <- State_codec.get_int r ~min:0 ~max:max_int

let read_cartridge ~mapper t r =
  read_cart_bytes t r;
  mapper t r;
  read_cart_banks t r ~first:0 ~last:(Array.length t.cart_banks - 1);
  read_cart_sram_bit t r

let write_disk t w =
  State_codec.put_bytes w t.disk;
  match t.disk_interface with
  | No_interface -> State_codec.put_int w interface_none
  | Hle_interface -> State_codec.put_int w interface_hle
  | Real_interface rom ->
    State_codec.put_int w interface_real;
    State_codec.put_bytes w rom
  | Cart_interface -> State_codec.put_int w interface_cart

let read_disk_image t r = t.disk <- State_codec.get_bytes r

let read_disk_interface t r =
  t.disk_interface <-
    (let tag = State_codec.get_int r ~min:0 ~max:max_int in
     if tag = interface_none then No_interface
     else if tag = interface_hle then Hle_interface
     else if tag = interface_real then begin
       let rom = State_codec.get_bytes r in
       if Bytes.length rom <> disk_rom_size then State_codec.fail "invalid disk interface ROM size";
       Real_interface rom
     end
     else if tag = interface_cart then Cart_interface
     else State_codec.fail "invalid disk interface")

let read_disk t r =
  read_disk_image t r;
  read_disk_interface t r

(* The section "fdc": the controller of format 3 up to the first sectioned
   states, which kept no time. *)
let read_untimed_fdc t r =
  Wd2793.set_disk_changed t.fdc (State_codec.get_bool r);
  Wd2793.read_untimed_state r t.fdc

let write_ppi t w =
  Array.iter (State_codec.put_bool w) t.keys;
  List.iter (State_codec.put_int w)
    [ t.ppi_a; t.ppi_c; t.ppi_ctrl; t.ppi_latch_a; t.ppi_b; t.ppi_row; t.ppi_c_high ]

let read_keys t r = Array.iteri (fun i _ -> t.keys.(i) <- State_codec.get_bool r) t.keys

let read_ppi_ports t r =
  t.ppi_a <- State_codec.get_int r ~min:0 ~max:255;
  t.ppi_c <- State_codec.get_int r ~min:0 ~max:255

(* The i8255 control word and the latches it can expose *)
let read_ppi_control t r =
  t.ppi_ctrl <- State_codec.get_int r ~min:ppi_set_mode ~max:255;
  t.ppi_latch_a <- State_codec.get_int r ~min:0 ~max:255;
  t.ppi_b <- State_codec.get_int r ~min:0 ~max:255;
  t.ppi_row <- State_codec.get_int r ~min:0 ~max:15

let read_ppi_c_high t r = t.ppi_c_high <- State_codec.get_int r ~min:0 ~max:15

let read_ppi t r =
  read_keys t r;
  read_ppi_ports t r;
  read_ppi_control t r;
  read_ppi_c_high t r

let write_psg t w =
  State_codec.put_int_array w t.psg;
  State_codec.put_int w t.psg_latch;
  State_codec.put_int w t.joy1

let read_psg_registers t r = State_codec.fill_int_array r ~min:0 ~max:255 t.psg

let read_psg_latch_and_joystick t r =
  t.psg_latch <- State_codec.get_int r ~min:0 ~max:255;
  t.joy1 <- State_codec.get_int r ~min:0 ~max:255

let read_psg t r =
  read_psg_registers t r;
  read_psg_latch_and_joystick t r

let write_bdos t w =
  State_codec.put_int w t.disk_dma;
  State_codec.put_int w t.con_esc;
  let files = Hashtbl.to_seq t.bdos_files |> List.of_seq |> List.sort (fun (a,_) (b,_) -> compare a b) in
  State_codec.put_int w (List.length files);
  List.iter (fun (fcb, (data, pos)) ->
    State_codec.put_int w fcb; State_codec.put_bytes w data; State_codec.put_int w pos) files

let read_disk_dma t r = t.disk_dma <- State_codec.get_int r ~min:0 ~max:65535
let read_con_esc t r = t.con_esc <- State_codec.get_int r ~min:0 ~max:3

let read_bdos_files t r =
  let files = State_codec.get_int r ~min:0 ~max:65536 in
  for _ = 1 to files do
    let fcb = State_codec.get_int r ~min:0 ~max:65535 in
    if Hashtbl.mem t.bdos_files fcb then State_codec.fail "duplicate saved FCB";
    let data = State_codec.get_bytes r in
    let pos = State_codec.get_int r ~min:0 ~max:max_int in
    Hashtbl.add t.bdos_files fcb (data, pos)
  done

let read_bdos t r =
  read_disk_dma t r;
  read_con_esc t r;
  read_bdos_files t r

let write_slot_returns t w =
  State_codec.put_int w (List.length t.rst30_pending);
  List.iter
    (fun { return_pc; saved_ppi_a; saved_slot3; continue_at = _ } ->
      State_codec.put_int w return_pc;
      State_codec.put_int w saved_ppi_a;
      State_codec.put_bool w (Option.is_some saved_slot3);
      Option.iter (State_codec.put_int w) saved_slot3)
    t.rst30_pending

(* The primary slots of a pending return, its secondary slot register unset *)
let read_primary_return r =
  let return_pc = State_codec.get_int r ~min:0 ~max:65535 in
  let saved_ppi_a = State_codec.get_int r ~min:0 ~max:255 in
  { return_pc; saved_ppi_a; saved_slot3 = None; continue_at = None }

let read_secondary_return r p =
  if State_codec.get_bool r then { p with saved_slot3 = Some (State_codec.get_int r ~min:0 ~max:255) }
  else p

let read_slot_returns t r =
  (* two integers and a flag at least *)
  let pending = State_codec.get_int r ~min:0 ~max:(State_codec.remaining r / 17) in
  t.rst30_pending <-
    List.init pending (fun _ ->
      let p = read_primary_return r in
      read_secondary_return r p)

(* Where the callers of {!write_slot_returns} go on, for the calls that come
   back through [slot_return_trap] *)
let write_slot_return_targets t w =
  State_codec.put_int w (List.length t.rst30_pending);
  List.iter
    (fun { continue_at; _ } ->
      State_codec.put_bool w (Option.is_some continue_at);
      Option.iter (State_codec.put_int w) continue_at)
    t.rst30_pending

let read_slot_return_targets t r =
  if State_codec.get_int r ~min:0 ~max:max_int <> List.length t.rst30_pending then
    State_codec.fail "not one target for each pending return";
  t.rst30_pending <-
    List.map
      (fun p ->
        if State_codec.get_bool r then
          { p with continue_at = Some (State_codec.get_int r ~min:0 ~max:65535) }
        else p)
      t.rst30_pending

let write_vdp t w =
  State_codec.put_int w t.frames;
  Vdp.write_state w t.vdp;
  Vdp.write_search_state w t.vdp

let read_frames t r = t.frames <- State_codec.get_int r ~min:0 ~max:max_int

let read_vdp t r =
  read_frames t r;
  Vdp.read_state r t.vdp;
  Vdp.read_search_state r t.vdp

(* The cassette image and how far its tape has moved. The deck counts CPU
   cycles from the restored time. *)
let write_cassette t w =
  State_codec.put_bool w (Option.is_some t.cassette);
  Option.iter
    (fun d ->
      State_codec.put_bytes w (Bytes.of_string (Cassette.cas (Cassette.tape d)));
      State_codec.put_int w
        (Cassette.position d ~cycle:(Z80.t_states t.cpu) ~motor:(cassette_motor t)))
    t.cassette

let read_cassette t r =
  if State_codec.get_bool r then begin
    let tape =
      match Cassette.of_cas (Bytes.to_string (State_codec.get_bytes r)) with
      | Ok tape -> tape
      | Error e -> State_codec.fail ("invalid saved cassette: " ^ e)
    in
    let position = State_codec.get_int r ~min:0 ~max:(Cassette.end_position tape) in
    t.cassette <- Some (Cassette.resume tape ~position ~cycle:(Z80.t_states t.cpu))
  end

(* The clock's last counted tick is a point on the CPU clock, checked
   against it on restore. *)
let write_rtc t w =
  State_codec.put_int w t.rtc_reg;
  Rtc.write_registers w t.rtc;
  Rtc.write_clock w t.rtc

let read_rtc_latch t r = t.rtc_reg <- State_codec.get_int r ~min:0 ~max:255

let read_rtc t r =
  read_rtc_latch t r;
  Rtc.read_registers r t.rtc;
  Rtc.read_clock r t.rtc ~cycle:(Z80.t_states t.cpu)

let write_msx_music t w =
  State_codec.put_int w t.opll_latch;
  State_codec.put_int_array w t.opll;
  State_codec.put_bool w t.msx_music;
  State_codec.put_bytes w t.music_rom

let read_opll t r =
  t.opll_latch <- State_codec.get_int r ~min:0 ~max:255;
  State_codec.fill_int_array r ~min:0 ~max:255 t.opll

let read_music_rom t r =
  let msx_music = State_codec.get_bool r in
  let rom = Bytes.to_string (State_codec.get_bytes r) in
  if (not msx_music) && (t.opll_latch <> 0 || Array.exists (( <> ) 0) t.opll) then
    State_codec.fail "invalid saved MSX-MUSIC: YM2413 writes without MSX-MUSIC";
  t.msx_music <- msx_music;
  t.music_rom <-
    (try music_rom_of_string ~msx_music rom
     with Invalid_argument e -> State_codec.fail ("invalid saved MSX-MUSIC: " ^ e))

let read_msx_music t r =
  read_opll t r;
  read_music_rom t r

let write_scc t w =
  State_codec.put_int w t.scc_plus_mode;
  Scc.write_state w t.scc

(* The mode the cartridge powers its SCC up in *)
let set_scc_power_up_mode t =
  let mode : Scc.mode =
    match t.cart_mapper with
    | Scc_plus _ -> Compatible
    | Plain _ | Konami | Konami_scc | Ascii8 | Ascii16 | Ascii8_sram _ | Ascii16_sram _ | Generic8
    | Generic16 | R_type | Harry_fox | Cross_blaim | Wonder_kid | Super_lode_runner | Majutsushi
    | Neo8 | Neo16 | Ram64 | Scc_cart -> Real
  in
  Scc.set_mode t.scc mode

let read_scc t r =
  set_scc_power_up_mode t;
  t.scc_plus_mode <- State_codec.get_int r ~min:0 ~max:255;
  (match t.cart_mapper with
   | Scc_plus _ -> Scc.set_mode t.scc (Scc_plus.chip_mode t.scc_plus_mode)
   | Plain _ | Konami | Konami_scc | Ascii8 | Ascii16 | Ascii8_sram _ | Ascii16_sram _ | Generic8
   | Generic16 | R_type | Harry_fox | Cross_blaim | Wonder_kid | Super_lode_runner | Majutsushi
   | Neo8 | Neo16 | Ram64 | Scc_cart ->
     if t.scc_plus_mode <> 0 then State_codec.fail "SCC+ mode register without an SCC+ cartridge");
  Scc.read_state r t.scc

let write_slot1 t w =
  match t.slot1 with
  | Empty_slot1 -> State_codec.put_int w slot1_empty
  | Pac_slot1 p ->
    State_codec.put_int w slot1_pac;
    Pac.write_state w p
  | Fmpac_slot1 f ->
    State_codec.put_int w slot1_fmpac;
    Fmpac.write_state w f
  | Msx_audio_slot1 b ->
    State_codec.put_int w slot1_msx_audio;
    Msx_audio_bios.write_state w b

let read_slot1 t r =
  t.slot1 <-
    (let tag = State_codec.get_int r ~min:0 ~max:max_int in
     if tag = slot1_empty then Empty_slot1
     else if tag = slot1_pac then Pac_slot1 (Pac.read_state r)
     else if tag = slot1_fmpac then Fmpac_slot1 (Fmpac.read_state r)
     else if tag = slot1_msx_audio && State_codec.version r >= 16 then
       Msx_audio_slot1 (Msx_audio_bios.read_state r)
     else State_codec.fail "invalid slot 1 cartridge")

let write_msx_audio t w =
  State_codec.put_bool w (Option.is_some t.y8950);
  Option.iter
    (fun y ->
      Y8950.write_state w y;
      Y8950.write_adpcm_state w y)
    t.y8950

(* With its BIOS the MSX-AUDIO is the slot 1 cartridge, a Panasonic FS-CA1. *)
let read_y8950 t r =
  if State_codec.get_bool r then
    t.y8950 <-
      Some (Y8950.read_state r ~periphery:(if has_msx_audio_bios t then Panasonic else Music_module))

let check_msx_audio t =
  if has_msx_audio_bios t && Option.is_none t.y8950 then
    State_codec.fail "MSX-AUDIO BIOS without its Y8950"

let read_adpcm t r =
  Option.iter (fun y -> Y8950.read_adpcm_state r y ~at:(Z80.t_states t.cpu)) t.y8950

let read_msx_audio t r =
  read_y8950 t r;
  check_msx_audio t;
  read_adpcm t r

let write_moonsound t w =
  State_codec.put_bool w (Option.is_some t.moonsound);
  Option.iter (Moonsound.write_state w) t.moonsound

let read_moonsound ~wave t r =
  if State_codec.get_bool r then
    t.moonsound <- Some (Moonsound.read_state r ~at:(Z80.t_states t.cpu) ~wave)

let write_cart_dac t w = State_codec.put_int w t.cart_dac

let read_cart_dac t r =
  t.cart_dac <- State_codec.get_int r ~min:(-dac_silence) ~max:(0xff - dac_silence);
  if t.cart_dac <> 0 && t.cart_mapper <> Majutsushi then
    State_codec.fail "a DAC level without a cartridge that has the DAC"

let write_section t (section : State_section.t) w =
  match section with
  | Memory -> write_memory t w
  | Cartridge ->
    invalid_arg "Msx.write_section: Cartridge_by_name took the place of Cartridge"
  | Cartridge_by_name -> write_cartridge t w
  | Cartridge_dac -> write_cart_dac t w
  | Disk -> write_disk t w
  | Fdc -> invalid_arg "Msx.write_section: Fdc_timed took the place of Fdc"
  | Fdc_timed -> Wd2793.write_state w t.fdc
  | Ppi -> write_ppi t w
  | Psg -> write_psg t w
  | Bdos -> write_bdos t w
  | Slot_returns -> write_slot_returns t w
  | Slot_return_targets -> write_slot_return_targets t w
  | Z80 -> Z80.write_state w t.cpu
  | Z80_irq_window -> Z80.write_irq_window w t.cpu
  | Z80_memptr -> Z80.write_memptr w t.cpu
  | Vdp -> write_vdp t w
  | Vdp_blink -> Vdp.write_blink w t.vdp
  | Vdp_adjust -> invalid_arg "Msx.write_section: Vdp_frame took the place of Vdp_adjust"
  | Vdp_frame -> Vdp.write_frame w t.vdp
  | Vdp_waiting -> Vdp.write_waiting w t.vdp
  | Vdp_sprites -> Vdp.write_sprites w t.vdp
  | Vdp_command_time ->
    invalid_arg "Msx.write_section: Vdp_engine took the place of Vdp_command_time"
  | Vdp_engine -> Vdp.write_engine w t.vdp
  | Cassette -> write_cassette t w
  | Rtc -> write_rtc t w
  | Msx_music -> write_msx_music t w
  | Scc -> write_scc t w
  | Slot1 -> write_slot1 t w
  | Msx_audio -> write_msx_audio t w
  | Moonsound -> write_moonsound t w

let serialize t = State_section.write (write_section t)

let restore_sections ~state =
  try
    let contents = State_section.read (State_codec.reader state) in
    let t = State_section.decode contents Memory read_memory in
    let read_section (section : State_section.t) =
      let read f = State_section.decode contents section (f t) in
      match section with
      | Memory -> () (* above: it makes the machine *)
      | Cartridge -> read (read_cartridge ~mapper:read_cart_mapper_code)
      | Cartridge_by_name -> read (read_cartridge ~mapper:read_cart_mapper_name)
      | Cartridge_dac -> read read_cart_dac
      | Disk -> read read_disk
      | Fdc -> read read_untimed_fdc
      | Fdc_timed -> read (fun t r -> Wd2793.read_state r t.fdc)
      | Ppi -> read read_ppi
      | Psg -> read read_psg
      | Bdos -> read read_bdos
      | Slot_returns -> read read_slot_returns
      | Slot_return_targets -> read read_slot_return_targets
      | Z80 -> read (fun t r -> Z80.read_state r t.cpu)
      | Z80_irq_window -> read (fun t r -> Z80.read_irq_window r t.cpu)
      | Z80_memptr -> read (fun t r -> Z80.read_memptr r t.cpu)
      | Vdp -> read read_vdp
      | Vdp_blink -> read (fun t r -> Vdp.read_blink r t.vdp)
      | Vdp_adjust -> read (fun t r -> Vdp.read_adjust r t.vdp)
      | Vdp_frame -> read (fun t r -> Vdp.read_frame r t.vdp)
      | Vdp_waiting -> read (fun t r -> Vdp.read_waiting r t.vdp)
      | Vdp_sprites -> read (fun t r -> Vdp.read_sprites r t.vdp)
      | Vdp_command_time -> read (fun t r -> Vdp.read_finished_command r t.vdp)
      | Vdp_engine -> read (fun t r -> Vdp.read_engine r t.vdp)
      | Cassette -> read read_cassette
      | Rtc -> read read_rtc
      | Msx_music -> read read_msx_music
      | Scc -> read read_scc
      | Slot1 -> read read_slot1
      | Msx_audio -> read read_msx_audio
      | Moonsound -> read (read_moonsound ~wave:true)
    in
    List.iter read_section (State_section.held contents);
    Ok t
  with State_codec.Invalid_state message -> Error message

(* Formats 1-18: one run of fields, each format's after the one before. *)
let restore_positional reader state =
  try
    let r = reader state in
    let t = read_machine r in
    read_cart_bytes t r;
    read_disk_image t r;
    read_cart_mapper_code t r;
    read_cart_banks t r ~first:0 ~last:3;
    read_mapper t r;
    read_psg_registers t r;
    read_keys t r;
    read_frames t r;
    read_cart_sram_bit t r;
    read_disk_dma t r;
    read_rtc_latch t r;
    if State_codec.version r >= 2 then Rtc.read_registers r t.rtc;
    read_con_esc t r;
    read_ppi_ports t r;
    read_slot3_sel t r;
    (* Formats 2-12 set a flag when a real interface ROM rode in the cart
       buffer; format 13 saves the interface at its end and keeps 0 here. *)
    let rom_in_cart =
      State_codec.version r >= 2
      && begin
        let flag = State_codec.get_int r ~min:0 ~max:1 <> 0 in
        if flag && State_codec.version r >= 13 then State_codec.fail "invalid disk interface";
        Wd2793.set_disk_changed t.fdc (State_codec.get_int r ~min:0 ~max:1 <> 0);
        flag
      end
    in
    read_psg_latch_and_joystick t r;
    let pending = State_codec.get_int r ~min:0 ~max:(State_codec.remaining r / 16) in
    t.rst30_pending <- List.init pending (fun _ -> read_primary_return r);
    read_bdos_files t r;
    (* Before v3 the controller was not saved: it is as at power-on. *)
    if State_codec.version r >= 3 then Wd2793.read_untimed_state r t.fdc;
    (* Before v4 the PPI had no control word and always behaved as the
       BIOS's 0x82 sets it: port A and C outputs, port B the keyboard. *)
    if State_codec.version r >= 4 then read_ppi_control t r else t.ppi_ctrl <- ppi_bios_mode;
    Z80.read_state r t.cpu;
    Vdp.read_state r t.vdp;
    (* Before v5 nothing read the port C high pins. A state saved after the
       BIOS set up the PPI has them equal to the latch; one saved with port
       C high as an input may not, but such a state has no tape either. *)
    if State_codec.version r >= 5 then read_ppi_c_high t r else t.ppi_c_high <- t.ppi_c lsr 4;
    if State_codec.version r >= 5 then read_cassette t r;
    let cycle = Z80.t_states t.cpu in
    (if State_codec.version r >= 6 then Rtc.read_clock r t.rtc ~cycle
     else Rtc.start_clock t.rtc ~cycle);
    if State_codec.version r >= 7 then read_cart_banks t r ~first:4 ~last:5;
    if State_codec.version r >= 8 then Vdp.read_search_state r t.vdp;
    if State_codec.version r >= 9 then read_opll t r;
    (* Before v10 the ports 0x7C/0x7D always reached the YM2413 and no
       MSX-MUSIC ROM was mounted: MSX-MUSIC built in, with no ROM. *)
    if State_codec.version r >= 10 then read_music_rom t r;
    (* Before v11 the SCC was not modelled: a Konami SCC cart's chip comes
       back at power-up. *)
    if State_codec.version r >= 11 then read_scc t r
    else begin
      set_scc_power_up_mode t;
      Scc.power_up t.scc
    end;
    (* Before v12 nothing could sit in slot 1. *)
    if State_codec.version r >= 12 then read_slot1 t r;
    if State_codec.version r >= 13 then begin
      read_disk_interface t r;
      let rec secondary = function
        | [] -> []
        | p :: rest ->
          let p = read_secondary_return r p in
          p :: secondary rest
      in
      t.rst30_pending <- secondary t.rst30_pending
    end
    else if rom_in_cart then begin
      (* Formats 2-12 put a real interface ROM in the cart buffer and showed
         slot 2 as an empty bus; it moves to its own slot, where it showed. *)
      if Bytes.length t.cart <> disk_rom_size then State_codec.fail "invalid disk interface ROM size";
      t.disk_interface <- Real_interface t.cart;
      set_cart t t.cart_mapper Bytes.empty
    end
    else
      (* Formats 1-12 put the stub in the cart buffer. Its program found
         it in slot 2 and keeps that slot id, so while a disk and a buffer
         are there the machine stays wired so. *)
      t.disk_interface <-
        (if Bytes.length t.disk > 0 && Bytes.length t.cart > 0 then Cart_interface else No_interface);
    (* Before v14 no MSX-AUDIO could be plugged. *)
    if State_codec.version r >= 14 then read_y8950 t r;
    check_msx_audio t;
    (* Before v15 the ADPCM unit was not saved: it never left its reset. *)
    if State_codec.version r >= 15 then read_adpcm t r;
    (* Before v17 no Moonsound could be plugged; before v18 its wave part
       was not saved. *)
    if State_codec.version r >= 17 then read_moonsound ~wave:(State_codec.version r >= 18) t r;
    State_codec.end_of_input r;
    Ok t
  with State_codec.Invalid_state message -> Error message

let restore_v1 ~state =
  let current = restore_positional State_codec.reader_with_current_v1_layout state in
  let legacy = restore_positional State_codec.reader state in
  match current, legacy with
  | Ok current, Ok legacy ->
      if serialize current = serialize legacy then Ok current
      else
        Error
          "ambiguous MSX state format 1: both payload layouts decode to different machine states"
  | Ok current, Error _ -> Ok current
  | Error _, Ok legacy -> Ok legacy
  | Error _, Error message -> Error message

let restore ~state =
  match
    (try Ok (State_codec.version (State_codec.reader state))
     with State_codec.Invalid_state message -> Error message)
  with
  | Error message -> Error message
  | Ok 1 -> restore_v1 ~state
  | Ok v when v <= State_codec.last_positional -> restore_positional State_codec.reader state
  | Ok _ -> restore_sections ~state


type display_mode = Vdp.display_mode =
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

let display_mode t = Vdp.display_mode t.vdp
let display_mode_to_string = Vdp.display_mode_to_string
let vram_read t addr = Vdp.vram_read t.vdp addr
