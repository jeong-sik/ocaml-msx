(* The Y8950's FM part (Opl) against openMSX 21.0's Y8950 on a fixed
   stimulus (test/y8950/), and the pitch the formula gives. *)

let failures = ref 0

let check name ok =
  if not ok then begin
    incr failures;
    Printf.printf "FAIL %s\n%!" name
  end

let read_lines path =
  let ic = open_in path in
  let rec go acc =
    match input_line ic with
    | l -> go (l :: acc)
    | exception End_of_file ->
      close_in ic;
      List.rev acc
  in
  go []

let words l = List.filter (( <> ) "") (String.split_on_char ' ' l)

let fresh () = Opl.create ~tick:0 ~registers:(Bytes.make Opl.registers '\000')

(* how often output [o] rises through 0 over [n] samples *)
let rises t o n =
  let c = ref 0 and prev = ref 0 in
  for _ = 1 to n do
    Opl.sample t;
    let v = Opl.output t o in
    if !prev <= 0 && v > 0 then incr c;
    prev := v
  done;
  !c

(* A lone carrier at F-number [fnum], block [block] sounds fnum x 49716 /
   2^(20 - block) Hz, the YM3812 manual's formula at the Y8950's sample
   rate. *)
let pitch () =
  List.iter
    (fun (fnum, block) ->
      let t = fresh () in
      List.iter
        (fun (r, v) -> Opl.write t r v)
        [ (0x23, 0x21); (0x43, 0x00); (0x63, 0xF0); (0x83, 0x0F); (0x20, 0x00); (0x40, 0x3F);
          (0xC0, 0x01); (0xA0, fnum land 0xFF); (0xB0, 0x20 lor (block lsl 2) lor (fnum lsr 8)) ];
      let n = 1 lsl 18 in
      ignore (rises t 0 64);
      let got = rises t 0 n in
      let want = fnum * n / (1 lsl (20 - block)) in
      check
        (Printf.sprintf "F-number %#x block %d: %d rises in %d samples, want %d" fnum block got n want)
        (abs (got - want) <= 1))
    [ (0x100, 4); (0x2AE, 3); (0x3FF, 1); (0x181, 6); (0x050, 7) ]

(* Pin 3 of the I/O port and the rhythm bits only gate; with no key the
   chip is silent and its mix 0. *)
let silence () =
  let t = fresh () in
  for _ = 1 to 1000 do Opl.sample t done;
  check "no key, no sound" (Opl.mix t = 0)

(* A synthesizer started at sample [k] with the registers of one that ran
   from 0 plays what the other plays for a note keyed after the start. *)
let late_start () =
  let regs = Bytes.make Opl.registers '\000' in
  let early = Opl.create ~tick:0 ~registers:regs in
  let setup = [ (0x23, 0xE1); (0x43, 0x00); (0x63, 0xF4); (0x83, 0x25); (0x20, 0xA1); (0x40, 0x18);
                (0x60, 0xF2); (0x80, 0x15); (0xC0, 0x06); (0xBD, 0xC0); (0xA0, 0x40) ] in
  List.iter (fun (r, v) -> Opl.write early r v; Bytes.set_uint8 regs r v) setup;
  let k = 123457 in
  for _ = 1 to k do Opl.sample early done;
  let late = Opl.create ~tick:k ~registers:regs in
  let key = (0xB0, 0x31) in
  Opl.write early (fst key) (snd key);
  Opl.write late (fst key) (snd key);
  let same = ref true in
  for _ = 1 to 20000 do
    Opl.sample early;
    Opl.sample late;
    if Opl.mix early <> Opl.mix late then same := false
  done;
  check "a late synthesizer plays a later note as an early one does" !same

let window_stats a =
  let n = float (Array.length a) in
  let sum = Array.fold_left (fun s v -> s +. float v) 0. a in
  let sq = Array.fold_left (fun s v -> s +. (float v *. float v)) 0. a in
  let mean = sum /. n in
  let zc = ref 0 in
  for i = 1 to Array.length a - 1 do
    if float a.(i - 1) <= mean && mean < float a.(i) then incr zc
  done;
  (sqrt (sq /. n), !zc)

let correlation a b =
  let n = float (Array.length a) in
  let mean x = Array.fold_left ( +. ) 0. x /. n in
  let ma = mean a and mb = mean b in
  let sab = ref 0. and saa = ref 0. and sbb = ref 0. in
  Array.iteri
    (fun i x ->
      let dx = x -. ma and dy = b.(i) -. mb in
      sab := !sab +. (dx *. dy);
      saa := !saa +. (dx *. dx);
      sbb := !sbb +. (dy *. dy))
    a;
  !sab /. sqrt (!saa *. !sbb)

let openmsx () =
  let writes, stop =
    List.fold_left
      (fun (ws, stop) l ->
        match words l with
        | [ "end"; n ] -> (ws, int_of_string n)
        | [ s; r; v ] -> ((int_of_string s, int_of_string r, int_of_string v) :: ws, stop)
        | _ -> failwith ("events.txt: " ^ l))
      ([], 0) (read_lines "y8950/events.txt")
  in
  let writes = List.rev writes in
  let first = ref 0 and window = ref 0 and windows = ref 0 in
  let theirs_rms = Array.make Opl.outputs [||] and theirs_zc = Array.make Opl.outputs [||] in
  List.iter
    (fun l ->
      match words l with
      | "#" :: _ -> ()
      | [ "first"; f; "window"; w; "windows"; n ] ->
        first := int_of_string f;
        window := int_of_string w;
        windows := int_of_string n
      | "rms" :: o :: vs -> theirs_rms.(int_of_string o) <- Array.of_list (List.map float_of_string vs)
      | "zc" :: o :: vs -> theirs_zc.(int_of_string o) <- Array.of_list (List.map int_of_string vs)
      | _ -> failwith ("openmsx.txt: " ^ l))
    (read_lines "y8950/openmsx.txt");
  check "the fixture covers the stimulus" (!first + (!windows * !window) <= stop);
  let t = fresh () in
  let pending = ref writes in
  let buf = Array.make_matrix Opl.outputs !window 0 in
  let ours_rms = Array.make_matrix Opl.outputs !windows 0. in
  let ours_zc = Array.make_matrix Opl.outputs !windows 0 in
  for n = 0 to !first + (!windows * !window) - 1 do
    let rec apply () =
      match !pending with
      | (s, r, v) :: rest when s <= n ->
        Opl.write t r v;
        pending := rest;
        apply ()
      | _ -> ()
    in
    apply ();
    Opl.sample t;
    if n >= !first then begin
      let w = (n - !first) / !window and i = (n - !first) mod !window in
      for o = 0 to Opl.outputs - 1 do
        buf.(o).(i) <- Opl.output t o
      done;
      if i = !window - 1 then
        for o = 0 to Opl.outputs - 1 do
          let r, z = window_stats buf.(o) in
          ours_rms.(o).(w) <- r;
          ours_zc.(o).(w) <- z
        done
    end
  done;
  (* openMSX records 8 times our scale. Its Y8950 is another model of the
     chip: the bass drum's and tom-tom's envelopes differ a little, and the hi-hat, snare
     and top cymbal are its own noise, about a third (hi-hat, cymbal) and
     four fifths (snare) as loud as the die-derived drums here, so for
     those three only where they sound is compared. *)
  let noise = [ 10; 11; 13 ] and bass_drum = 9 and tom_tom = 12 in
  for o = 0 to Opl.outputs - 1 do
    let ours = ours_rms.(o) and theirs = theirs_rms.(o) in
    let loud = List.filter (fun i -> ours.(i) > 20.) (List.init !windows Fun.id) in
    let sorted f = List.map f loud |> List.sort compare |> Array.of_list in
    let at q a = a.(min (Array.length a - 1) (Array.length a * q / 100)) in
    let corr = correlation ours theirs in
    let alone = List.filter (fun i -> theirs.(i) < 1.) loud in
    check (Printf.sprintf "output %d: sounds in the stimulus" o) (loud <> []);
    check (Printf.sprintf "output %d: sounds only where openMSX does (%d windows)" o (List.length alone))
      (alone = []);
    let floor = if o = bass_drum || o = tom_tom then 0.98 else if List.mem o noise then 0.99 else 0.995 in
    check (Printf.sprintf "output %d: loudness follows openMSX (corr %.4f)" o corr) (corr >= floor);
    if not (List.mem o noise) then begin
      let ratio = at 50 (sorted (fun i -> theirs.(i) /. ours.(i))) in
      check (Printf.sprintf "output %d: one scale with openMSX (x%.2f)" o ratio) (ratio >= 7.8 && ratio <= 8.5);
      let off = sorted (fun i -> abs (ours_zc.(o).(i) - theirs_zc.(o).(i))) in
      check (Printf.sprintf "output %d: pitch follows openMSX (median off by %d)" o (at 50 off)) (at 50 off <= 1);
      check (Printf.sprintf "output %d: pitch follows openMSX (90%% off by %d or less)" o (at 90 off))
        (at 90 off <= 8)
    end
  done

let () =
  pitch ();
  silence ();
  late_start ();
  openmsx ();
  if !failures > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failures;
    exit 1
  end;
  print_endline "opl: all checks passed"
