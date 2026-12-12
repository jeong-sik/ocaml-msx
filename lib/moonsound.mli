(** The Sunrise Moonsound's YMF278B (OPL4) as the machine sees it: its FM
    part, a YMF262 (OPL3) on ports 0xC4-0xC7, as openMSX 21.0's
    YMF278B.cc and YMF262.cc have it (GPL, read for behaviour only).

    - 0xC4 selects a register of the first bank (000h-0FFh), 0xC6 one of
      the second (100h-1FFh); 0xC5 and 0xC7 write the selected register
      and read it back. Outside OPL3 mode (105h bit 0 clear) a write to
      the second bank lands in the first, except 105h itself.
    - 0xC4 and 0xC6 read the status: bit 7 IRQ, bit 6 timer 1, bit 5
      timer 2, bit 0 busy for 56 master clocks (about 6 T-states) after a
      select or a write, and bit 1 once, on the first read after NEW2
      (105h bit 1) is first set.
    - Timer 1 counts 72 x 38 clocks of the YMF278B's 33.8688 MHz (about
      80.8 us), timer 2 four times that, from 256 - 02h (03h) to the
      overflow, which sets its flag and starts the next count. R#4 bit 7
      clears both flags; otherwise bits 6 and 5 mask them and bits 0 and
      1 start and stop the timers. A flag is set even while masked; an
      unmasked one sets the IRQ bit and pulls the Z80's interrupt line.

    The registers are machine state: the save state carries them whether
    or not sound is on, and the sound ({!Opl3}) starts from them. *)

type t

val registers : int
(** 512: registers 000h-1FFh. *)

val create : unit -> t
(** Power-on: every register 0, timers stopped, both flags unmasked, not
    busy, NEW2 never set. *)

val write_address : t -> at:int -> second:bool -> int -> unit
(** Port 0xC4 ([second] false) or 0xC6 ([second] true) at T-state [at]:
    selects a register of that bank. *)

val data_register : t -> int
(** The register a data write reaches now (see above). *)

val write_data : t -> at:int -> int -> unit
(** Port 0xC5 or 0xC7 at T-state [at]: writes {!data_register}. *)

val read_status : t -> at:int -> int
(** Port 0xC4 or 0xC6 at T-state [at]. *)

val read_data : t -> int
(** Port 0xC5 or 0xC7: the selected register as last written. *)

val sync : t -> at:int -> unit
(** Brings the timers up to T-state [at]. *)

val irq_from : t -> int
(** The T-state from which the chip pulls the interrupt line, if nothing
    reaches it before: 0 while its IRQ bit is set, the next overflow of a
    running unmasked timer, or [max_int]. *)

val register : t -> int -> int
(** Register [r] (taken modulo 512) as last written. *)

val register_file : t -> Bytes.t
(** The 512 registers, shared: the sound starts from them. *)

val latch : t -> int

val write_state : State_codec.writer -> t -> unit

val read_state : State_codec.reader -> at:int -> t
(** Reads what {!write_state} wrote, in a machine at T-state [at]. Fails
    on a register file of another size, a latch past 1FFh, a status or
    mask with other bits, an IRQ bit that disagrees with the flags, a
    timer overflow or busy time further ahead of [at] than they can be. *)
