(** Panasoft SW-M001 PAC SRAM cartridge (openMSX 21.0
    src/memory/MSXPac.cc). Writing 0x4D and 0x69 to 0x5FFE and 0x5FFF opens
    8190 bytes of SRAM at 0x4000-0x5FFD. Closed, the cart reads 0xFF and
    drops stores into the SRAM. *)

type t

val sram_size : int
(** 0x1FFE (8190) bytes. *)

val file_size : int
(** openMSX's PAC file: the 16-byte header "PAC2 BACKUP DATA" and the SRAM,
    8206 bytes. *)

val unlocks : int -> int -> bool
(** [unlocks a b]: 0x5FFE holding [a] and 0x5FFF holding [b] open the SRAM
    (0x4D and 0x69). *)

val create : unit -> t
(** A new PAC: SRAM 0xFF, both registers 0xFF, so closed. *)

val read : t -> int -> int
(** Read an address of page 1 (0x4000-0x7FFF). *)

val write : t -> int -> int -> unit
(** Write an address of page 1. *)

val sram : t -> Bytes.t
(** The SRAM, shared with the cart. *)

val of_file : string -> (t, string) result
(** A PAC from an openMSX PAC file. [Error] for another size or header.
    The registers are at power-up (closed). *)

val to_file : t -> string

val blank_sram : unit -> Bytes.t
(** A new SRAM, 0xFF throughout. *)

val sram_of_file : string -> (Bytes.t, string) result
(** The SRAM in an openMSX PAC file (the PAC's or the FM-PAC's). *)

val file_of_sram : Bytes.t -> string

val read_sram : State_codec.reader -> Bytes.t
(** An SRAM saved with [State_codec.put_bytes]; refuses another size. *)

val write_state : State_codec.writer -> t -> unit
(** The SRAM and both registers. *)

val read_state : State_codec.reader -> t
