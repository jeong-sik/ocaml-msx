(** A saved machine as named sections (docs/rfc/0001-save-state-sections.md).

    Two features that each add state add a section each: they share no number
    and no position in the payload. A section's layout never changes under
    its name; a new layout takes a new constructor and a new name. *)

type t =
  | Memory  (** RAM, its mapper, the built-in ROMs, the secondary slot register *)
  | Cartridge
      (** the slot 2 cartridge of the builds that numbered the mappers; read,
          no longer written *)
  | Cartridge_by_name  (** the slot 2 cartridge: its bytes, SRAM, mapper and banks *)
  | Cartridge_dac  (** what the DAC of the slot 2 cartridge puts out *)
  | Disk  (** the floppy image and the disk interface *)
  | Fdc
      (** the WD2793 of the builds whose controller kept no time; read, no
          longer written *)
  | Fdc_timed  (** the WD2793, drive A and the command that is running *)
  | Ppi  (** the i8255 and the keyboard matrix it reads *)
  | Psg  (** the PSG's registers and the joystick it reads *)
  | Bdos  (** the BDOS traps: transfer address, open files, console *)
  | Slot_returns  (** the inter-slot calls that have yet to return *)
  | Slot_return_targets
      (** where the callers of {!constructor-Slot_returns} go on, when the call
          returns to a trap in place of the caller *)
  | Z80
  | Z80_irq_window  (** whether an IRQ now follows LD A,I or LD A,R *)
  | Z80_memptr  (** the Z80's internal address register *)
  | Vdp  (** the VDP and the count of its frames *)
  | Vdp_blink  (** where the R#13 blink is, and the field S#2 EO names *)
  | Vdp_adjust
      (** how far down R#18 had moved the picture in the builds whose pictures
          all came 262 or 313 lines apart; read, no longer written *)
  | Vdp_frame  (** where the frame and its display line counter are *)
  | Vdp_waiting  (** the register bits that wait for the next line *)
  | Vdp_sprites  (** where the last sprite collision was *)
  | Vdp_command_time
      (** the time a VDP block command had left in the builds that wrote its
          result when it started; read, no longer written *)
  | Vdp_engine  (** the VDP command that is running and its next VRAM access *)
  | Cassette
  | Rtc
  | Msx_music  (** the YM2413's registers, and MSX-MUSIC's ROM *)
  | Scc  (** the SCC and the SCC+ mode register *)
  | Slot1  (** the cartridge in slot 1 *)
  | Msx_audio  (** the Y8950 with its ADPCM unit *)
  | Moonsound

(** What a state without the section means. It was saved by a build that did
    not know the section, as {!write} leaves none out. *)
type when_absent =
  | Refuse  (** The state is refused. *)
  | Fill
      (** The feature was not there: the restored machine keeps what a new
          machine has, or what its reader works out for it. *)
  | From of t  (** The state may hold this older section in its place. *)

val name : t -> string

val all : t list
(** The sections a state is written with, in that order. Each comes after
    those its reader needs: {!constructor-Memory} makes the machine, and
    what counts from the CPU's time follows {!constructor-Z80}. *)

val when_absent : t -> when_absent

val write : (t -> State_codec.writer -> unit) -> string
(** The state whose sections the function writes the bodies of. *)

type contents

val read : State_codec.reader -> contents
(** Raises {!State_codec.Invalid_state} for a name this build does not know,
    a section that comes twice, one that is missing against {!when_absent},
    or one beside the section it replaces. *)

val held : contents -> t list
(** The sections the state holds, in the order of {!all}; an older section
    stands where the one that replaced it would. *)

val decode : contents -> t -> (State_codec.reader -> 'a) -> 'a
(** Reads the section's body. What the function raises names the section,
    and so does a body it did not read to its end. *)
