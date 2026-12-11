(** Konami's SCC+ sound cartridge: an SCC-I chip and RAM, no ROM (openMSX
    21.0 src/sound/MSXSCCPlusCart.cc). The machine holds the RAM, the four
    mapper registers and the mode register; these functions decode a CPU
    access. *)

(** Which cartridge: the mapper register values (low 4 bits) that have a
    RAM block. [Snatcher] 0-7 (64KB), [Sd_snatcher] 8-15 (64KB), [Expanded]
    0-15 (128KB, openMSX "scc+"). *)
type kind = Snatcher | Sd_snatcher | Expanded

val ram_size : kind -> int

val chip_mode : int -> Scc.mode
(** The SCC-I mode a mode register value sets: [Plus] with bit 5, else
    [Compatible]. *)

val read : kind -> ram:Bytes.t -> banks:int array -> mode:int -> Scc.t -> at:int -> int -> int
(** What the CPU reads at slot address [a] at T-state [at]. Outside
    0x4000-0xBFFF, and where the register selects no block, 0xFF. The SCC
    window, when open, comes first. *)

val write : kind -> ram:Bytes.t -> banks:int array -> mode:int -> Scc.t -> at:int -> int -> int -> int
(** [write ... a v] at T-state [at]: stores into RAM, a mapper register, the
    mode register or the SCC as the cartridge decodes [a], and returns the
    mode register's new value. Writing the mode register also sets the
    SCC-I's mode. *)
