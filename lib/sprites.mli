(** 스프라이트 규칙 — VDP 구조체와 무관한 순수 함수. *)

type mode = Mode1 | Mode2

type env = {
  regs : int array;
  vr : int -> int;  (** 논리 VRAM 주소 → 바이트 *)
  mode : mode;
}

type row = {
  index : int;
  x0 : int;
  bits : int;
  colour : int;
  cc : bool;
  ic : bool;
}

val entries : env -> int list
(** 목록에 든 번호들. *)

val attribute : env -> int -> int -> int
(** [attribute e i k]: byte [k] of entry [i]: Y, X and the pattern. *)

val colour_byte : env -> int -> int -> int
(** [colour_byte e i row]: the colour (bits 0-3) and EC (bit 7) of pattern row
    [row] of entry [i]. Mode 1 has one for all rows. *)

val displayed : env -> int list -> int -> row list
(** [displayed e indices line]: [line] 에 표시되는 스프라이트 행(번호 순). *)

val paint : env -> opaque0:bool -> row list -> int array -> unit
(** 한 줄의 픽셀을 길이 256 배열에 채운다. 투명은 -1. *)

type check = {
  stop : int;  (** 목록을 끝낸 번호, 종결자가 없으면 32 *)
  over : int option;  (** 줄당 제한을 넘은 첫 스프라이트 번호 *)
  collision : int option;  (** 표시되는 스프라이트 둘이 겹친 맨 왼쪽 x *)
}

val check : env -> opaque0:bool -> line:int -> check
(** 표시 줄 [line] 의 스프라이트에서 VDP 가 알아내는 것. *)
