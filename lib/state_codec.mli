(** Versioned binary state primitives. No closures or runtime values are decoded.
    Malformed input raises [Invalid_state], never partially publishes a machine. *)
exception Invalid_state of string

type writer
type reader

val writer : unit -> writer
val finish : writer -> string
val reader : string -> reader
(* Decode a v1 envelope using the post-#38 payload layout. *)
val reader_with_current_v1_layout : string -> reader
val format : int
(* The layout version [finish] writes, and the newest [reader] takes. It
   stays: what a machine saves changes by its sections (State_section). *)
val last_positional : int
(* The last version whose payload is one run of fields, each version's
   after the one before. Later payloads are named sections. *)
val version : reader -> int
(* Layout version of the decoded state: 1 (pre-#38), 2 (#38 envelope),
    3 (#47 WD2793 drive state), 4 (i8255 control word), 5 (cassette) or
    6 (RTC clock), 7 (NEO banks), 8 (VDP search), 9 (YM2413 registers),
    10 (MSX-MUSIC built in or not, and its ROM), 11 (SCC and SCC+
    cartridges), 12 (the PAC or FM-PAC in slot 1), 13 (the disk interface
    in slot 3-3), 14 (the MSX-AUDIO's Y8950), 15 (its ADPCM unit), 16
    (the MSX-AUDIO BIOS in slot 1), 17 (the Moonsound's FM part), 18 (its
    wave part) or 19 (named sections). *)
val end_of_input : reader -> unit
val remaining : reader -> int
val fail : string -> 'a

val put_int : writer -> int -> unit
val get_int : reader -> min:int -> max:int -> int
val put_bool : writer -> bool -> unit
val get_bool : reader -> bool
val put_bytes : writer -> bytes -> unit
val get_bytes : reader -> bytes
val put_writer : writer -> writer -> unit
(* What the second writer holds, as [put_bytes] would put it. *)
val get_reader : reader -> reader
(* A reader of the next [put_writer] alone; the given one moves past it. *)
val put_int_array : writer -> int array -> unit
val fill_int_array : reader -> min:int -> max:int -> int array -> unit
