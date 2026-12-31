(** When the V9938 lets the command engine and the CPU reach VRAM.

    The display and the sprites take most of the memory accesses of a line; the
    rest are access slots at fixed places. The engine and the CPU each use a
    slot per access, and the CPU goes first.

    The places and the waits were measured on real V9938s by the openMSX
    project (doc/internal/vdp-vram-timing and VDPAccessSlots, revision of
    December 2026, for the bitmap modes, the only ones that run commands).
    Times are VDP ticks, 1368 to a line, from the line's horizontal sync. *)

val ticks_per_line : int

(** The slots of a line of one kind. *)
type table

val screen_off : table
(** The border above and below the display, and any line with R#1 BL clear. *)

val sprites_off : table
(** A display line with sprites disabled (R#8 SPD set). *)

val sprites_on : table

(** Every [tick] is a place in a line, 0 to 1367, and every answer counts from
    it, so that it may lie in the next line. *)

val engine_slot : table -> tick:int -> wait:int -> int
(** The engine's next access when it has to wait [wait] ticks after [tick]. *)

val next_slot : table -> tick:int -> int
(** The first slot after [tick]. *)

val cpu_slots : table -> tick:int -> last:int option -> int list
(** The slots that a CPU access takes from the engine, in order, when the VDP
    registers it at [tick]. [last] is the slot of the CPU access before. None
    when that one still fills the only place the VDP has for an access. *)
