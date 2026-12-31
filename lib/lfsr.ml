(* A linear map on [bits] bits as its columns: column i is the image of bit
   i alone. See lfsr.mli. *)

let max_bits = 62

let apply columns state =
  let r = ref 0 in
  Array.iteri (fun i c -> if (state lsr i) land 1 = 1 then r := !r lxor c) columns;
  !r

(* [compose a b] maps x to a (b x). *)
let compose a b = Array.map (apply a) b

let advance ~bits ~step state n =
  if n < 0 then invalid_arg "Lfsr.advance: negative step count";
  if bits < 1 || bits > max_bits then invalid_arg "Lfsr.advance: bits outside 1-62";
  (* Powers of one map commute, so the order the squares are applied in does
     not matter. *)
  let rec go acc power n =
    if n = 0 then acc
    else go (if n land 1 = 1 then apply power acc else acc) (compose power power) (n lsr 1)
  in
  go state (Array.init bits (fun i -> step (1 lsl i))) n
