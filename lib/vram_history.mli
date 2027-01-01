(** What the writes of this frame and the one before it have written over in the
    VRAM, so that a picture can be drawn from the bytes each of its lines was
    shown with. Writes are numbered from 0 on. *)

type t

val create : unit -> t

val written : t -> int
(** How many writes there have been: the number of the next one. *)

val record : t -> int -> char -> unit
(** [record t a old]: a write is about to put another byte in the place of [old]
    at [a]. *)

val start_frame : t -> unit
(** Drops the writes from before the last call. *)

val take_back : t -> Bytes.t -> from:int -> until:int -> unit
(** [take_back t vram ~from ~until]: [vram] is as it was before the write [from],
    and becomes what it was before the write [until]. It goes back no further
    than the writes that are kept. *)
