(** ocaml-msx 코어 계약.

    코어는 순수하다: 시간·파일·난수를 스스로 읽지 않는다. 프레임은
    {!step} 호출로만 진행한다. P0 의 Z80 과 P1 의 V9938(TMS 호환)·PPI·
    RAM 매퍼를 배선한 MSX2 머신이다.

    Sound is the PSG, the key click, MSX-MUSIC's YM2413 (ports 0x7C/0x7D),
    a slot 1 FM-PAC's YM2413, a slot 2 cartridge's Konami SCC, an
    MSX-AUDIO's Y8950 (FM part and ADPCM) and a Moonsound's YMF278B (FM
    part, an OPL3, and wave part) as PCM, on request: {!start_audio}. A save
    state is the whole machine, mounted media included, as named sections
    ({!State_section}); the older formats 1-18 are read too. File IO
    belongs to callers. *)

type key =
  | Up
  | Down
  | Left
  | Right
  | Space
  | Trigger_a
  | Trigger_b
  | Shift
  | Ctrl
  | Graph
  | Esc
  | Return
  | Function of int
  | Char of char
  | Backspace
  | Select

type machine = {
  ram_kb : int;  (** 64 / 128 / 256 / 512 *)
  vram_kb : int;  (** 128 (MSX2). 16 만 에뮬레이트됨 *)
  roms : string list;
      (** C-BIOS 순서: [main(32KB); logo(16KB); sub(16KB); music] — 없는
          것은 빈 문자열이나 생략. [music] 은 MSX-MUSIC ROM
          (C-BIOS [cbios_music.rom], 16KB)으로, 슬롯 3-1 의 page 1 에
          보인다 ({!create}). 카트리지는 {!load_cartridge}. *)
}

type t

(** ASCII8 carts with battery RAM. A bank value that has the bit just above the
    ROM's banks (0x80 for Wizardry) shows the RAM in its 8KB window. *)
type ascii8_sram =
  | Ascii8_2kb  (** 2KB; stores reach 0x8000-0xBFFF *)
  | Ascii8_8kb  (** 8KB; stores reach 0x8000-0xBFFF *)
  | Koei  (** 32KB in four pages; stores reach 0x4000-0x5FFF and 0x8000-0xBFFF *)
  | Wizardry  (** 8KB; stores reach 0x8000-0xBFFF *)

(** ASCII16 carts with battery RAM. Bank 0x10 shows the RAM in its 16KB window;
    stores reach 0x8000-0xBFFF. *)
type ascii16_sram = Ascii16_2kb | Ascii16_8kb

(** Where a plain ROM starts: at the 16KB page the routine pointers of its "AB"
    header fall in (openMSX RomPlain::guessLocation), or at a fixed address *)
type plain_start = Header | At_0000 | At_4000 | At_8000 | At_c000

(** The 16KB pages openMSX RomPageNN fills, named as its ROM types are *)
type plain_pages =
  | Page0 | Page1 | Page01 | Page2 | Page12 | Page012 | Page3 | Page23 | Page123 | Page0123

(** How a plain ROM fills its slot. [Mirrored] places it from its start and
    repeats it over the rest of the 64KB; [Normal] leaves the rest unmapped
    (openMSX RomPlain). [Pages] fills the named pages, lowest first, with the
    8KB banks of the ROM in order, over again when they run out, and leaves the
    others unmapped (openMSX RomPageNN). An unmapped page reads 0xFF. *)
type plain_layout = Mirrored of plain_start | Normal of plain_start | Pages of plain_pages

(** Cartridge mapper. [Plain] is a ROM of up to 64KB with no banking; the others bank
    8KB/16KB windows the way the named hardware does (openMSX RomKonami /
    RomKonamiSCC / RomAscii8 / RomAscii16 / RomGeneric8kB / RomGeneric16kB /
    RomNeo8 / RomNeo16), some with battery RAM (RomAscii8_8 / RomAscii16_2).
    [R_type], [Harry_fox], [Cross_blaim], [Wonder_kid] and [Super_lode_runner]
    are the mappers of one game each (RomRType and so on). [Majutsushi] is
    [Konami] with an 8-bit DAC, which takes the writes to 0x5000-0x5FFF
    (RomMajutsushi) and joins the sound ({!start_audio}).
    [Konami_scc] carts also carry the SCC sound chip ({!Scc}), at
    0x9800-0x9FFF while bank 3's register has its low six bits set.
    [Ram64] is the RAM cartridge {!insert_ram_cartridge} plugs in.
    [Scc_cart] is openMSX's empty Konami SCC cartridge (extension "scc"):
    the SCC mapper and chip, no ROM; slot 2 reads 0xFF outside the SCC.
    [Scc_plus] is Konami's SCC+ sound cartridge ({!Scc_plus}): an SCC-I and
    64KB or 128KB of RAM, no ROM. Plug the two with
    [load_cartridge ~mapper] and an empty string (for [Scc_plus], bytes to
    put at the front of its RAM). The disk interface has slot 3-3 of its
    own, so they stay next to a disk ({!load_disk}, {!boot_disk}). *)
type cart_mapper =
  | Plain of plain_layout | Konami | Konami_scc | Ascii8 | Ascii16 | Ascii8_sram of ascii8_sram
  | Ascii16_sram of ascii16_sram | Generic8 | Generic16 | R_type | Harry_fox | Cross_blaim
  | Wonder_kid | Super_lode_runner | Majutsushi | Neo8 | Neo16 | Ram64 | Scc_cart
  | Scc_plus of Scc_plus.kind

val mappers : cart_mapper list
(** Every mapper. *)

val mapper_name : cart_mapper -> string
(** The name [boot.exe --cart-mapper] takes and saved states hold. *)

val takes_rom : cart_mapper -> bool
(** Whether {!load_cartridge} plugs a ROM in with it: not for the RAM
    cartridge, nor for the sound cartridges without a ROM. *)

val create : machine:machine -> t
(** [create_with ~msx_music:true]: the machine with MSX-MUSIC built in. *)

val create_with : msx_music:bool -> machine:machine -> t
(** A machine with MSX-MUSIC built in or not. MSX2+ machines have it; an
    MSX1 does not, and an MSX2 may or may not (openMSX's C-BIOS MSX2
    machine does not). The core has no MSX1 model; a caller that wants one
    passes [false].

    With [msx_music], the ports 0x7C (register) and 0x7D (data) reach a
    YM2413, and the fourth ROM of [machine.roms], if given, sits in
    secondary slot 3-1, page 1 (0x4000-0x7FFF), where openMSX 21.0's
    C-BIOS_MSX2+ machine puts MSX-MUSIC. Software that searches the slots
    for "APRLOPLL" at 0x4018 finds it there. C-BIOS's cbios_music.rom has
    the signature but no FM-BIOS: its entry points from 0x4110 only print
    "music: ... called" through the debug ports 0x2E/0x2F, which this core
    writes to stderr. Software that plays FM through ports 0x7C/0x7D
    sounds; software that calls the FM-BIOS does not. Slot 3-1 is the NMS 8250's
    empty secondary slot, so the ROM moves nothing: RAM (3-2), the main and
    sub ROMs (0, 3-0), the disk interface (3-3) and the cartridge slots 1
    and 2 stay where they were. Without a fourth ROM, slot 3-1 reads 0xFF
    and the ports still reach the YM2413, as format 9 states had them.

    Without [msx_music], nothing listens at 0x7C/0x7D and slot 3-1 reads
    0xFF.

    Raises [Invalid_argument] when the fourth ROM is not a power of two up
    to 16KB (a smaller one repeats over the page, as openMSX's
    MSXMusicBase reads it), or is given with [msx_music = false]. *)

val msx_music : t -> bool
(** Whether MSX-MUSIC is built in ({!create_with}). *)

val name : t -> string


val fdc_recent_calls : unit -> (int * int * int * int) array
(** Recent accesses to the FDC window (kind, address 0x7FF8-0x7FFF, value,
    caller pc), newest last, ring of 256. kind 0 = read, 1 = write. Boot
    diagnosis for loaders that program the WD2793 directly. *)

val load_cartridge : ?mapper:cart_mapper -> t -> string -> unit
(** Plug in a cartridge. Without [mapper] the type is guessed from the ROM
    ({!guess_mapper}); pass it to override a wrong guess. ASCII and NEO
    banks reset to block 0, most others to blocks 0-3. Battery RAM starts at 0xFF, as openMSX's does with no saved
    file.
    @raise Invalid_argument for [~mapper:Ram64]: use {!insert_ram_cartridge}. *)

val cart_sram : t -> string option
(** What the battery RAM of the cartridge in slot 2 holds: 2KB, 8KB or 32KB
    with nothing around it, as openMSX keeps it in the cartridge's [.SRAM]
    file. [None] for a cartridge without battery RAM, or no cartridge. *)

val set_cart_sram : t -> string -> (unit, string) result
(** Puts a {!cart_sram} of an earlier run back. [Error], with nothing
    changed, when the cartridge has no battery RAM or one of another size. *)

val insert_ram_cartridge : t -> unit
(** Plug a 64KB RAM cartridge into slot 2, as openMSX's [-extb ram64k] does:
    RAM over all four pages, every byte 0xFF, slot 2 not expanded. It replaces
    a ROM cartridge. It does not mix with the disk warm-up: C-BIOS puts the
    system area (pages 2 and 3) in this cart, and {!boot_disk} moves those
    pages to slot 3-2, away from it.
    Some MSX1 tape loaders look for RAM by switching primary slots only; the
    NMS8250's RAM sits in expanded slot 3-2, and this cart gives them RAM in
    a primary slot. *)

(** Cartridge slot 1, empty on the NMS 8250. A PAC or an FM-PAC answers in
    its page 1 (0x4000-0x7FFF) only; openMSX puts its "pac" and "fmpac"
    extensions in slot 1 when slot 2 holds a cart. The MSX-AUDIO with its
    BIOS ({!insert_msx_audio}) answers in all four pages. *)
type slot1 =
  | Empty_slot1
  | Pac_slot1 of Pac.t
  | Fmpac_slot1 of Fmpac.t
  | Msx_audio_slot1 of Msx_audio_bios.t

val insert_pac : t -> Pac.t -> unit
(** Plug a PAC SRAM cart into slot 1, in place of what was there (an
    MSX-AUDIO with its BIOS comes out whole, Y8950 too). The
    machine shares [Pac.t] with the caller, who can keep the SRAM in a file
    with {!Pac.to_file} when the run ends. *)

val insert_fmpac : t -> Fmpac.t -> unit
(** Plug an FM-PAC into slot 1, in place of what was there (an MSX-AUDIO
    with its BIOS comes out whole, Y8950 too). Its YM2413 joins the sound
    from this T-state on, starting from its registers ({!Msx_audio.set_fmpac}).

    MSX-MUSIC ({!create_with}) and an FM-PAC are two chips, as in openMSX:
    0x7FF4/0x7FF5 reach the FM-PAC's alone; ports 0x7C/0x7D reach
    MSX-MUSIC's, and the FM-PAC's too while 0x7FF6 bit 0 is set. Each
    keeps its own latch and registers. The FM-PAC weighs 13/9 of
    MSX-MUSIC in the mix (openMSX's volumes 13000 and 9000). *)

val eject_slot1 : t -> unit
(** Slot 1 empty again; an MSX-AUDIO with its BIOS comes out whole. *)

val slot1 : t -> slot1

val insert_msx_audio : ?bios:Msx_audio_bios.t -> t -> unit
(** Plug an MSX-AUDIO cartridge, from this T-state on, at reset, in place
    of the one there was.

    Without [bios] it has no ROM: the Y8950 ({!Y8950}) of openMSX's
    "audio" extension, without that extension's 8-bit DAC on port 0x0A
    and its MIDI ports, on ports 0xC0 (latch, status) and 0xC1 (data). It
    takes no slot, so it goes with any cartridge. Software that drives the
    ports finds the chip by its status (bits 1 and 2 read 1); software
    that calls the MSX-AUDIO BIOS through the extended BIOS finds nothing.

    With [bios] it is a Panasonic FS-CA1: the BIOS ROM and its RAM take
    slot 1 ({!Msx_audio_bios}), in place of a PAC or an FM-PAC, and the
    chip answers at 0xC0/0xC1 and 0xC2/0xC3 only once the BIOS turns
    those ports on through 0x7FFF. Its I/O pin 3 lets the sound out when
    low ({!Y8950.periphery}). The ROM is the operator's; the machine runs
    without it. The machine shares [Msx_audio_bios.t] (bank, ports, RAM)
    with the caller: plug a fresh {!Msx_audio_bios.create} for a cartridge
    at power-on.

    A timer or ADPCM flag the chip does not mask pulls the Z80's interrupt
    line, as the VDP's does. The ADPCM unit has 256KB of sample memory
    ({!Y8950_adpcm}), the size openMSX gives the "audio" extension, with
    the BIOS too: a real FS-CA1 has 32KB. The FM
    part and the ADPCM unit join the sound ({!Msx_audio.set_y8950}). A
    second call puts a fresh chip in. *)

val eject_msx_audio : t -> unit
(** Ports 0xC0-0xC3 answer nothing again; with the BIOS, slot 1 is empty. *)

val msx_audio_inserted : t -> bool

val insert_moonsound : ?rom:Ymf278.rom -> t -> unit
(** Plug a Sunrise Moonsound, from this T-state on, at power-on, in place
    of the one there was: its YMF278B's FM part ({!Moonsound}, an OPL3)
    on ports 0xC4-0xC7 and its wave part ({!Ymf278}) on 0x7E/0x7F, with
    640 KB of sample RAM and [rom], the YRW801 wave ROM, when given
    (without it its 2 MB read FFh). It takes no slot, so it goes with any
    cartridge and with an MSX-AUDIO (0xC0-0xC3). A timer flag the chip
    does not mask pulls the Z80's interrupt line, as the VDP's does. Both
    parts join the sound ({!Msx_audio.set_moonsound}). *)

val eject_moonsound : t -> unit
(** Ports 0xC4-0xC7, 0x7E and 0x7F answer nothing again. *)

val moonsound_inserted : t -> bool

val cart_mapper : t -> cart_mapper
(** The mapper the plugged-in cart is using ([Plain (Mirrored Header)] when none
    is plugged in, [Ram64] for a RAM cartridge). *)

val guess_mapper : string -> cart_mapper
(** Guess a ROM's mapper by counting its bank-register writes. [Plain] for a ROM
    under 64KB, or a 64KB one without an "AB" header at its first byte
    (openMSX RomFactory). A larger one is taken for Konami, Konami SCC, ASCII8
    or ASCII16, never for another mapper. A plain ROM is [Mirrored Header], but
    a BASIC program of at most 16KB is [Pages Page2]. A heuristic — the caller can
    override with [load_cartridge ~mapper]. *)

val palette_entries : t -> (int * int * int) array
(** 팔레트 레지스터 16색의 RGB (채널 확대 후). 부트 판정 재료. *)

val mem_read : t -> int -> int
(** Read the byte the Z80 sees at a 16-bit address (slots, mapper, and all).
    For tests and debugging. A read has the Z80's side effects: reading an
    SCC's deformation register (0x98E0-0x98FF in Real mode) writes 0xFF
    to it. *)

val mem_write : t -> int -> int -> unit
(** Write a byte at a 16-bit address as the Z80 would — into RAM, or as a bank
    select in a MegaROM's cart window. For tests and debugging. *)

type disk_rom
(** A real disk interface ROM image, checked and given an "AB" header. *)

val disk_rom_of_string : string -> (disk_rom, string) result
(** Parse a real disk ROM dump (e.g. NMS8250, cbios_disk.rom). The first 16KB
    are used; a shorter image is an error. A ROM without its own "AB" header
    gets one whose INIT is the disk INIENV entry. The caller reads the file. *)

val insert_cassette : t -> string -> (unit, string) result
(** Put a CAS image in the cassette deck, rewound, from the current CPU
    cycle on. The tape moves while software runs the motor (PPI port C bit
    4 = 0) and shows on PSG R#14 bit 7. Error when the image holds no CAS
    block header; the machine is unchanged then. *)

val load_disk : ?interface_rom:bool -> ?disk_rom:disk_rom -> t -> string -> unit
(** Plug a floppy image (raw .dsk, 512 bytes a sector) into drive A. The
    disk interface sits in slot 3-3, as in an NMS 8250: its ROM in page 1,
    the WD2793 register window (0x3FF8-0x3FFF) in every page. Slot 2 keeps
    its cartridge, so a game or sound cartridge stays plugged next to a
    disk game. By default no ROM shows until {!boot_disk}, which boots the
    disk, mounts a stub: its BIOS entries are HLE traps the step loop
    services against the image. [~interface_rom:true] shows the stub at
    once. C-BIOS then finds its "AB" header and calls INIT, which enters the
    boot sector in the middle of the BIOS's own start; a loader that calls
    the BIOS from there can reboot the machine (#11). [~disk_rom] mounts that real ROM instead and
    lets its code drive the WD2793 model; the traps stand back.

    A machine restored from format 12 or older with a disk and a slot 2
    buffer keeps the wiring those formats had: the stub in the slot 2
    buffer, seen there and in 3-3. Its program read slot 2 as the
    interface's slot. *)

val disk_image : t -> string option
(** Copy of the current floppy bytes, including guest writes, for multi-disk
    session retention. None when no disk is mounted. *)

val change_disk : t -> string -> (unit, string) result
(** Replace the mounted floppy without rebooting or changing CPU, RAM, VDP,
    keyboard, frame count or DMA address. Invalid images preserve the machine.
    Cached open files are invalidated: callers must reopen against new media.
    Persist {!serialize} first to retain outgoing disk writes. *)

val boot_disk : t -> (unit, string) result
(** Replay the Disk ROM's second-stage call onto a machine whose C-BIOS boot
    has already run: boot sector to 0xC000, RAM in page 0, CALL 0xC01E with
    carry set. Needs {!load_disk} first and ~720 frames of C-BIOS stepped
    before it, so the inter-slot primitives sit in RAM. It mounts the stub
    interface ROM unless one shows, puts page 1 on the interface and pages
    0, 2 and 3 on slot 3-2 (RAM), and names slot 3-3 (0x8F) in DRVTBL and in
    the H.PHYD hook. This is the path a game's
    loader runs to its title on; the cart-INIT path reboots mid-boot (see
    the implementation note). *)

val set_fdc_trace : bool -> unit
(** Each write to the FDC window, with the last 64 instruction PCs, to
    stderr. Off by default. *)

val set_ppi_trace : bool -> unit
(** Slot select (0xA8) and mapper (0xFC-0xFF) writes to stderr. Off by
    default. *)

val set_disk_call_log : bool -> unit
(** Record each disk BIOS entry the running code reaches — for learning the
    convention a given .dsk expects. Off by default. *)

val disk_call_entries : unit -> (int * int * int * int * int * int) list
(** [(pc, a, bc, de, hl, f)] per disk BIOS entry, in order. *)

type bios_vector_origin =
  | From_rom  (** the main BIOS ROM holds the return address *)
  | From_ram  (** RAM or a DOS load area holds it: an external caller *)

val set_bios_vector_log : bool -> unit
(** Record every fixed-page-0 BIOS vector served by the plain-CALL trap, with
    the CALL's own return address. Off by default. *)

val bios_vector_entries : unit -> (int * int * bios_vector_origin) list
(** [(pc, return_address, origin)] per served vector, in call order. [origin]
    separates a ROM stub's own call from a disk kernel's or game's call, so a
    bare count for one vector cannot be read as "the game called it". *)

val bios_vector_origin : t -> int -> bios_vector_origin
(** [bios_vector_origin t addr] — whether [addr] sits in the main BIOS ROM
    under the current slot selection, or anywhere else. *)

val bdos_counts : unit -> int array
(** Per-function BDOS call counts indexed by function number — which
    functions a loader actually exercises. For boot diagnosis. *)

val set_key : t -> key -> pressed:bool -> bool
(** 논리 키를 누르거나 뗀다. 키보드 매트릭스 키와 조이스틱 1 입력
    (Trigger_a/b, 방향키) 은 true. 자리가 없는 키(표 밖 글자, F6 이상) 는
    아무것도 바꾸지 않고 false. 방향키(Up/Down/Left/Right)는 커서(키보드 행 8)
    와 조이스틱 1 방향 비트(PSG R#14 비트 0-3)를 함께 구동한다 — BIOS
    GTSTCK(0)(커서)과 GTSTCK(1)/PSG 직독(조이스틱)을 한 키로 커버한다. *)

val port_in : t -> int -> int
val port_out : t -> int -> int -> unit
(** Z80 이 보는 I/O 포트를 직접 읽고 쓴다 — 키보드·PSG 계약 테스트용. *)

val step : t -> frames:int -> unit
(** [frames] 프레임만큼 진행. 한 프레임 = 262 라인 × 228 사이클. 프레임
    N 은 CPU 의 누적 T-state 가 N × 59736 에 닿는 명령에서 끝난다: 마지막
    명령이 넘긴 사이클은 다음 프레임에서 빠지므로 프레임 경계가 밀리지
    않는다. *)

val frame_number : t -> int
(** Completed frames since creation; preserved by save states. *)

(** {1 Sound}

    The PSG, the key click, the YM2413 of MSX-MUSIC ({!create_with}), the
    YM2413 of an FM-PAC in slot 1 ({!insert_fmpac}), the Konami SCC of a
    cartridge in slot 2 ([Konami_scc], [Scc_cart], [Scc_plus]), the Y8950
    of an MSX-AUDIO, FM part and ADPCM ({!insert_msx_audio}), and the
    YMF278B of a Moonsound, its OPL3 FM part and its wave part
    ({!insert_moonsound}). {!Msx_audio} gives the timing, the grids and
    how they are mixed.

    The key click is PPI port C bit 7, a 1-bit source mixed with the PSG
    (The MSX Red Book, ch. 1; MSX2 Technical Handbook, fig. 5.10). It
    follows the port C pins: high from power-on until the BIOS first drives
    port C high as an output, then bit 7 of what it drives; while port C
    high is an input the pins, and the click, hold. Its level, 0.756 of a PSG channel at
    volume 15, is openMSX 21.0's ratio ({!Msx_audio.click_level}). Port C
    bit 5, the cassette write signal, is not mixed: on an MSX it goes,
    filtered, to the cassette MIC line and not to the sound output (Red
    Book, ch. 1), and openMSX passes it to the cassette port only.

    The levels follow openMSX 21.0's machine volumes for C-BIOS_MSX2+
    (PSG 21000, PPI 16000, MSX-MUSIC 9000), except the ratio between the
    PSG and the YM2413, which stays 1:1 (a PSG channel at volume 15 is
    4096, the YM2413's outputs are summed as {!Ym2413} gives them): that is
    this emulator's own choice, not openMSX's. The FM-PAC's YM2413 weighs
    13/9 of MSX-MUSIC's, openMSX's volumes 13000 (extensions/fmpac.xml) and
    9000. The SCC follows openMSX's
    ratio to the PSG: amplification 1/128 against the PSG's 1.0 (SCC.cc,
    AY8910.cc) at the cartridge's volume against the PSG's 21000: 9000 for
    a ROM cartridge, 11500 for the empty SCC cartridge (extensions/scc.xml),
    13000 for the SCC+ cartridges (Konami_Snatcher_Sound_Cartridge.xml).
    The Y8950 follows openMSX's ratio as well: a channel at full volume
    is 12000/21000 of a PSG channel at volume 15 (extensions/audio.xml,
    Y8950.cc, AY8910.cc), while its I/O pin 3 lets the sound out as the
    Philips Music Module's does. The Moonsound too: volume 17000
    (extensions/moonsound.xml) against the PSG's 21000, its OPL3 at
    1/4096 and its wave part at 1/32768 of what each makes (YMF262.cc,
    SoundDevice.cc), each at the mix level F8h or F9h sets (bits 0-2 the
    left, 3-5 the right: 0 dB, then 3 dB steps to -18 dB, 7 off), the
    two sides averaged.
    The SCC's registers, and the FM-PAC's YM2413 through 0x7FF5, are
    written at the T-state the instruction that writes them starts: the
    core gives memory writes no cycle within the instruction, so they land
    up to its length early, where port writes (0x7D) land on their
    cycle.

    Sound only listens. Turning it on, taking samples or never asking
    changes neither the machine's path nor the bytes {!serialize} returns.
    With sound off nothing is synthesized. *)

val start_audio : t -> rate:int -> unit
(** From the current T-state on, make [rate] samples a second. A call while
    sound is on starts over: samples not yet taken are dropped.

    Every grid counts from T-state 0, so the samples do not depend on when
    sound was turned on or how often they are taken. Turned on later than
    T-state 0, the first sample comes some 24 ms on ({!Msx_audio.create}). What a later start
    cannot know is the generator state that writes before it left; it is
    built as if the registers had held their present values since T-state
    0. Compared with sound on from T-state 0:
    - A PSG tone channel whose period changed before the start keeps the
      same pitch at another phase. The noise register and the envelope
      step are where the grid puts them. The envelope is taken as started
      at T-state 0 with the present R#11-12: its first ramp ends at
      512 x EP T-states, up to 9.4 seconds in. For the shapes that hold
      (all but 8, 10, 12 and 14) the level is the same once that ramp and
      the one the program started have both ended.
    - The YM2413 starts every slot from reset, as {!Ym2413.resume} says. A
      note keyed before the start is silent until its key goes off and on
      again, and a note released before it loses the rest of its release.
      The first note keyed on a channel after the start can differ for its
      first samples: up to 63 (1.3 ms) for a channel never keyed before,
      up to 349 (7 ms) in the cases measured for one keyed before. The
      rhythm mode's hi-hat and top cymbal differ too, and a test register
      (0x0F) other than 0 before the start moves the LFO and the envelope
      counter.
    - The Y8950's FM part starts as {!Opl.create} says, and the
      Moonsound's OPL3 as {!Opl3.create} says: every envelope silent, a
      key held on sounds only after it goes off and on again, and the
      hi-hat, snare and cymbal follow an earlier start only once their
      operators have been keyed.
    - The Moonsound's wave part starts as {!Ymf278_synth.create} says:
      every slot off, so a note keyed before the start is silent until
      it is keyed again or its wave is loaded again; each slot's LFO at 0
      until its 68h-7Fh bit 5 resets it, and a TL still moving at the
      value its register holds. Its envelope counter runs on the sample
      index.
    - The SCC has no such state: its level is a function of its registers
      and the sample index ({!Scc.output}), so a later start plays the same
      samples.
    {!restore} returns a machine with sound off; turn it on again, and the
    same applies from the restored T-state. Raises [Invalid_argument]
    unless [0 < rate <= 3579545]. *)

val take_audio : t -> Bytes.t option
(** The samples finished since sound was turned on or last taken, 16-bit
    signed little endian, mono, up to the current T-state. [None] while
    sound is off. Samples not taken stay in memory: about 358 MB per hour
    of machine time at 49716 Hz. *)

val audio_clipped : t -> int option
(** How many samples so far were clipped to the 16-bit range. [None] while
    sound is off. *)

val wav_header : rate:int -> data_bytes:int -> Bytes.t
(** The 44-byte WAV header for [data_bytes] of {!take_audio}'s samples at
    [rate]; {!Msx_audio.wav_header} gives the limits. *)

val set_rtc_time : t -> Rtc.time -> unit
(** Set the RP5C01 date and time from the current CPU cycle on. A machine
    whose time is never set starts at 00-00-00 00:00:00. *)

val dump_pc : t -> int
(** 현재 PC — 부트 하네스 판정용. *)

val screen_text : t -> string
(** The characters of the picture {!frame_rgb} draws, a line for every row: 40
    columns in TEXT1, 80 in TEXT2 and 32 in the tile modes. Empty in the bitmap
    modes. See {!Vdp.shown_text}. *)

val set_watch_enter : int -> int -> unit
(** PC 가 lo 이상 hi 미만 구간에 처음 들어가면 직전 40스텝을 stderr 로. *)

val set_trace_from : int -> int -> unit
(** PC 가 [pc] 에 도달하면 그 시점부터 [n] 스텝을 stderr 로 트레이스. *)

val set_pc_hist : bool -> unit
val pc_histogram : unit -> int array
(** PC 상위 바이트별 실행 횟수 (256 버킷). *)

val set_ldirvm_log : bool -> unit
(** LDIRVM(0x005C) 호출 추적 on/off — 부트 디버깅용. *)

val ldirvm_log_calls : unit -> (int * int * int) list
(** (HL=src, DE=dst, BC=len) — set_ldirvm_log true 후 step 에 수집. *)

val set_watch_mem : int list -> unit
(** RAM 쓰기 감시 주소 목록 — 부팅 중 시스템 변수 초기화 추적용. *)

val watch_mem_entries : unit -> (int * int * int * int) list
(** (명령 서수, 주소, 값, 근접 PC) — 시간 순. PC 는 폴링된 사이클
    중간이라 정확한 명령 경계가 아니다. *)

val vram_hex : t -> int -> int -> unit
(** VRAM [from] 부터 [len] 바이트 hex 를 stderr 로. *)

val ram_hex : t -> int -> int -> unit
(** RAM [from] 부터 [len] 바이트 hex 를 stderr 로 — 페이지0 스왑 게임
    코드 해독용. 매퍼 세그먼트 0 기준. *)

val vdp_write_log : t -> (int * int * int) list
(** VDP 포트 쓰기 로그 — 부트 디버깅용. *)

val tx_state : t -> bool * int * int * int * int
(** (전송 중, transfer 횟수, 남은 줄, 줄 내 남은 바이트, 현재 Y). *)

val vdp_status0 : t -> int
val vdp_line : t -> int * int
(** S#0 현재값 — 부트 디버깅용. *)

val vdp_irq_active : t -> bool
(** VDP 인터럽트 라인 상태 — 부트 디버깅용. *)

val cpu_halted : t -> bool
val cpu_iff1 : t -> bool
(** Z80 HALT 상태 — 부트 디버깅용. *)

val vdp_regs : t -> int array
(** VDP 레지스터 — 부트 디버깅용. *)

val ppi_a : t -> int
(** PPI 포트 A (슬롯 셀렉트) — 부트 디버깅용. *)

val slot3_sel : t -> int
(** 슬롯3 서브슬롯 선택(0xFFFF) — 부트 디버깅용. *)

val cmd_history : t -> (int * int * int * int) list

val debug_dump : t -> unit
(** VDP 레지스터·VRAM 통계·PPI 를 stderr 로 — 부트 디버깅용. *)

val frame_dims : t -> int * int
(** Native frame size; query again after a display mode change. *)

val frame_rgb : t -> string
(** The picture, each line as it was last shown. {!step} ends below the picture,
    so this is the whole of the last frame, without what the program has drawn
    since for the next one. A restored machine has no last frame: its picture is
    drawn from the VRAM and the registers as they are. *)

val serialize : t -> string
(** Versioned, checksummed machine snapshot. Includes mounted ROM/disk bytes,
    writable SRAM, pending VDP transfers and open BDOS files. Debug histories
    are excluded. No file IO; the caller must persist the returned bytes. *)

val restore : state:string -> (t, string) result
(** Rejects invalid version, checksum, truncated data or invalid device state.
    Returns a new independent machine; the old machine is never modified. *)

(** 관측 — 화면을 그리지 않는 클라이언트(텍스트 keeper)가 기계 상태를 읽는
    면. 프레임 픽셀은 {!frame_rgb}, 여기는 그 아래의 구조다. *)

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
  | Undefined of int  (** M1=bit0 … M5=bit4 로 읽은 5비트 코드 *)

val display_mode : t -> display_mode
val display_mode_to_string : display_mode -> string

type sprite = Vdp.sprite = { index : int; x : int; y : int; pattern : int; colour : int }

(** The names and the sprites of the picture {!frame_rgb} draws; see {!Vdp.shown}.
    {!display_mode}, {!vdp_regs} and {!vram_read} are those of the moment, which
    may belong to the next picture already. *)
type row = Vdp.row = { mode : display_mode; names : string }
type shown = Vdp.shown = { rows : row list; sprites : sprite list }

val shown : t -> shown

val vram_read : t -> int -> int
(** VRAM 한 바이트. name table(R#2<<10)·SAT(R#5<<7) 을 관측자가 직접 읽는다. *)
