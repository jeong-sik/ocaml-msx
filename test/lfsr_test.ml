(* Lfsr.advance against the register stepped one shift at a time, and the
   PSG noise register's period. *)

let failures = ref 0

let check name cond =
  if not cond then begin
    incr failures;
    Printf.eprintf "FAIL %s\n%!" name
  end

(* The PSG's: bit 0 xor bit 3 into bit 16. The YM2413's (emu2413): a set
   bit 0 xors the taps 0x800200 in before the shift. *)
let psg s = (s lsr 1) lor (((s lxor (s lsr 3)) land 1) lsl 16)
let opll s = if s land 1 <> 0 then (s lxor 0x800200) lsr 1 else s lsr 1

let rec walk step s n = if n = 0 then s else walk step (step s) (n - 1)

let () =
  List.iter
    (fun (name, bits, step) ->
      List.iter
        (fun n ->
          check
            (Printf.sprintf "%s: %d steps at once are %d steps one by one" name n n)
            (Lfsr.advance ~bits ~step 1 n = walk step 1 n))
        [ 0; 1; 2; 3; 17; 18; 1000; 65535; 65536; 123457; 1_000_003 ];
      check (name ^ ": from another state") (Lfsr.advance ~bits ~step 0x1234 4567 = walk step 0x1234 4567))
    [ ("PSG", 17, psg); ("YM2413", 23, opll) ];
  (* 2^17 - 1 is prime, so returning to 1 after 131071 shifts and not
     before 1 shift means the register runs through every non-zero state *)
  check "the PSG noise register repeats after 131071 shifts" (walk psg 1 131071 = 1);
  check "and not after one" (psg 1 <> 1);
  check "advance agrees across a whole period" (Lfsr.advance ~bits:17 ~step:psg 1 (131071 * 5 + 9) = walk psg 1 9);
  check "a negative count is refused"
    (match Lfsr.advance ~bits:17 ~step:psg 1 (-1) with _ -> false | exception Invalid_argument _ -> true);
  if !failures > 0 then begin
    Printf.eprintf "lfsr_test: %d failure(s)\n%!" !failures;
    exit 1
  end;
  print_endline "lfsr_test: all pass"
