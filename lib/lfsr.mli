(** Jumping a linear feedback shift register ahead.

    A sound chip's noise comes from a shift register that steps a fixed
    number of times per chip clock. To start listening at clock [n] with the
    register where it would be had it run from power-on, the caller needs
    the state after [n] steps without taking them. Each step is a linear map
    over GF(2) on the register's bits, so [n] steps are that map's [n]th
    power, found by repeated squaring in [log n] compositions. *)

val advance : bits:int -> step:(int -> int) -> int -> int -> int
(** [advance ~bits ~step state n] is [state] after [n] applications of
    [step]. [step] must be linear over GF(2) on the low [bits] bits
    ([step (a lxor b) = step a lxor step b], [step 0 = 0]) and keep its
    result in those bits; it is called [bits] times. Raises
    [Invalid_argument] when [n < 0] or [bits] is outside 1-62. *)
