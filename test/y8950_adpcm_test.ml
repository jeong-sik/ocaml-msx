(* MSX-AUDIO's ADPCM unit on its own: its output against openMSX 21.0 for
   one stimulus (y8950/adpcm_fixture.py), the sample memory, the flags and
   their T-states, and its save block. y8950_adpcm_machine_test.ml has it
   in a machine. *)

let failures = ref 0

let check name cond =
  if not cond then begin
    incr failures;
    Printf.eprintf "FAIL %s\n%!" name
  end

let tick = Y8950_adpcm.tick_cycles

(* A write lands between two chip samples, as the fixture puts it. *)
let write_at = 54

(* Flags as a list, newest first *)
let logging () =
  let log = ref [] in
  ({ Y8950_adpcm.set = (fun f -> log := `Set f :: !log); reset = (fun f -> log := `Reset f :: !log) }, log)

let read_lines path =
  In_channel.with_open_text path In_channel.input_all
  |> String.split_on_char '\n'
  |> List.filter (( <> ) "")

let words l = String.split_on_char ' ' l |> List.filter (( <> ) "")

(* --- against openMSX *)

(* openMSX makes sound in stretches, after the emulation has run past
   them. Its ADPCM output (Y8950Adpcm::calcSample) and its silence check
   (Y8950::checkMuteHelper) read register 07h as the emulation left it, so
   the stretch in which a sample ends without repeat comes out silent from
   its start to that end. In the recording those silent runs span 418 and
   451 samples; a stretch is taken to be shorter than this. *)
let stretch = 1024

let openmsx () =
  let events =
    List.filter_map
      (fun l ->
        match words l with
        | [ "end"; _ ] -> None
        | [ s; r; v ] -> Some (int_of_string s, int_of_string r, int_of_string v)
        | _ -> failwith ("adpcm_events.txt: " ^ l))
      (read_lines "y8950/adpcm_events.txt")
  in
  let first = ref 0 and runs = ref [] in
  List.iter
    (fun l ->
      match words l with
      | "#" :: _ -> ()
      | [ "first"; f; "samples"; _ ] -> first := int_of_string f
      | [ v; n ] -> runs := (int_of_string v, int_of_string n) :: !runs
      | _ -> failwith ("adpcm_openmsx.txt: " ^ l))
    (read_lines "y8950/adpcm_openmsx.txt");
  let theirs = Array.of_list (List.concat_map (fun (v, n) -> List.init n (fun _ -> v)) (List.rev !runs)) in
  let samples = !first + Array.length theirs in
  let last_write = List.fold_left (fun m (s, _, _) -> max m s) 0 events in
  check "the recording outlasts the stimulus" (samples > last_write);
  let a = Y8950_adpcm.create () in
  let ours = Array.make samples 0 in
  (* the samples at which the samples played without repeat end *)
  let ends = ref [] in
  let pending = ref events in
  for k = 0 to samples - 1 do
    Y8950_adpcm.sync a ~at:(tick * k) Y8950_adpcm.no_flags;
    ours.(k) <- Y8950_adpcm.level a;
    let rec apply () =
      match !pending with
      | (s, r, v) :: rest when s <= k ->
        Y8950_adpcm.write a ~at:((tick * k) + write_at) Y8950_adpcm.no_flags r v;
        (match Y8950_adpcm.next_flag a with
         | Some (Eos, at) when r = 0x07 && v = 0xA0 -> ends := (at / tick) :: !ends
         | Some _ | None -> ());
        pending := rest;
        apply ()
      | _ -> ()
    in
    apply ()
  done;
  let ends = List.rev !ends in
  let differ =
    List.filter_map
      (fun i -> if ours.(!first + i) <> theirs.(i) then Some (!first + i, theirs.(i)) else None)
      (List.init (Array.length theirs) Fun.id)
  in
  let n = List.length differ in
  check (Printf.sprintf "two samples played once (%d)" (List.length ends)) (List.length ends = 2);
  check (Printf.sprintf "every sample as openMSX plays it, but %d" n) (n < stretch * List.length ends);
  let near e k = k <= e && k > e - stretch in
  check "the samples openMSX drops lie in a stretch before an end of sample"
    (List.for_all (fun (k, _) -> List.exists (fun e -> near e k) ends) differ);
  check "openMSX is silent from the first of them to that end"
    (List.for_all
       (fun e ->
         match List.filter (near e) (List.map fst differ) with
         | [] -> true
         | k :: _ -> List.for_all (fun j -> theirs.(j - !first) = 0) (List.init (e - k + 1) (( + ) k)))
       ends);
  check "each sample sounds, and ends at its end of sample"
    (List.for_all (fun e -> ours.(e) <> 0 && ours.(e + 1) = 0) ends)

(* --- the unit's registers *)

let w a ~at r v = Y8950_adpcm.write a ~at Y8950_adpcm.no_flags r v

let memory () =
  let a = Y8950_adpcm.create () in
  let flags, log = logging () in
  (* bytes 4-7: start and stop unit 1 *)
  List.iter (fun (r, v) -> w a ~at:0 r v) [ (0x08, 0x00); (0x09, 0x01); (0x0A, 0x00); (0x0B, 0x01); (0x0C, 0x00) ];
  Y8950_adpcm.write a ~at:0 flags 0x07 0x60;
  check "memory write mode: busy off, buffer ready"
    (!log = [ `Set Y8950_adpcm.Buf_rdy; `Reset Y8950_adpcm.Pcm_bsy ]);
  log := [];
  List.iter (fun v -> Y8950_adpcm.write a ~at:0 flags 0x0F v) [ 0x11; 0x22; 0x33 ];
  check "each byte written sets buffer ready" (!log = [ `Set Buf_rdy; `Set Buf_rdy; `Set Buf_rdy ]);
  log := [];
  Y8950_adpcm.write a ~at:0 flags 0x0F 0x44;
  check "the byte at stop sets end of sample" (!log = [ `Set Eos; `Set Buf_rdy ]);
  Y8950_adpcm.write a ~at:0 flags 0x0F 0x55;
  log := [];
  Y8950_adpcm.write a ~at:0 flags 0x07 0x20;
  check "memory read mode sets buffer ready" (List.mem (`Set Y8950_adpcm.Buf_rdy) !log);
  let reads = List.init 8 (fun _ -> Y8950_adpcm.read_data a ~at:0 flags) in
  check
    (Printf.sprintf "read: two dummy bytes, the memory from start (wrapped once), then 0 [%s]"
       (String.concat " " (List.map (Printf.sprintf "%02x") reads)))
    (reads = [ 0x55; 0x55; 0x55; 0x22; 0x33; 0x44; 0; 0 ]);
  check "reading past stop sets end of sample" (List.hd !log = `Set Y8950_adpcm.Eos);
  (* a ROM in place of the memory reads 0 and takes nothing *)
  w a ~at:0 0x08 0x01;
  w a ~at:0 0x07 0x60;
  w a ~at:0 0x0F 0x99;
  w a ~at:0 0x07 0x20;
  let rom = List.init 3 (fun _ -> Y8950_adpcm.read_data a ~at:0 Y8950_adpcm.no_flags) in
  w a ~at:0 0x08 0x00;
  w a ~at:0 0x07 0x20;
  let ram = List.init 3 (fun _ -> Y8950_adpcm.read_data a ~at:0 Y8950_adpcm.no_flags) in
  check "the ROM bit: reads 0, the memory keeps its byte"
    (List.nth rom 2 = 0 && List.nth ram 2 = 0x55);
  (* 64KB: unit 0x4000 is byte 0x10000, which wraps to byte 0 *)
  w a ~at:0 0x08 0x02;
  List.iter (fun (r, v) -> w a ~at:0 r v) [ (0x09, 0x00); (0x0A, 0x40); (0x0B, 0x00); (0x0C, 0x40) ];
  w a ~at:0 0x07 0x60;
  w a ~at:0 0x0F 0x77;
  w a ~at:0 0x08 0x00;
  List.iter (fun (r, v) -> w a ~at:0 r v) [ (0x0A, 0x00); (0x0C, 0x00) ];
  w a ~at:0 0x07 0x20;
  let wrapped = List.init 3 (fun _ -> Y8950_adpcm.read_data a ~at:0 Y8950_adpcm.no_flags) in
  check "64KB addresses wrap" (List.nth wrapped 2 = 0x77)

(* One 4-byte unit of nibbles 7 (the level climbs) at DELTA-N 0x8000: a
   nibble every 2 samples, 8 nibbles. *)
let climbing ?(repeat = false) a ~at =
  List.iter (fun (r, v) -> w a ~at r v)
    [ (0x08, 0x00); (0x09, 0x00); (0x0A, 0x00); (0x0B, 0x00); (0x0C, 0x00); (0x07, 0x60) ];
  List.iter (fun _ -> w a ~at 0x0F 0x77) [ 1; 2; 3; 4 ];
  List.iter (fun (r, v) -> w a ~at r v) [ (0x07, 0x00); (0x10, 0x00); (0x11, 0x80); (0x12, 0xFF) ];
  w a ~at 0x07 (if repeat then 0xB0 else 0xA0)

let playback () =
  let start = 100 in
  let a = Y8950_adpcm.create () in
  climbing a ~at:((tick * start) + write_at);
  (* the step starts at 0x10000 - 0x8000: nibble n is taken at sample 2n - 1
     after the start, the eighth at 15 *)
  let eos = tick * (start + 15) in
  check "playing the memory: end of sample is the next flag, at the last nibble"
    (Y8950_adpcm.next_flag a = Some (Eos, eos));
  let flags, log = logging () in
  Y8950_adpcm.sync a ~at:(eos - 1) flags;
  check "not before" (!log = []);
  let level = Y8950_adpcm.level a in
  check (Printf.sprintf "the level climbs (%d)" level) (level > 0);
  let low = Y8950_adpcm.read_output a ~at:(eos - 1) flags 0x13 and high = Y8950_adpcm.read_output a ~at:(eos - 1) flags 0x14 in
  let read = ((((high lsl 8) lor low) lxor 0x8000) - 0x8000) asr 4 in
  check (Printf.sprintf "registers 13h and 14h read the output (%d, level %d)" read level) (read = level);
  Y8950_adpcm.sync a ~at:eos flags;
  check "end of sample at its T-state" (!log = [ `Set Y8950_adpcm.Eos ]);
  check "without repeat the unit stops" (Y8950_adpcm.next_flag a = None);
  Y8950_adpcm.sync a ~at:(eos + tick) flags;
  check "and is silent from the next sample" (Y8950_adpcm.level a = 0);
  (* with repeat the unit restarts at the last nibble, its step one DELTA-N
     back as at START: again 15 samples on *)
  let a = Y8950_adpcm.create () in
  climbing ~repeat:true a ~at:((tick * start) + write_at);
  Y8950_adpcm.sync a ~at:eos Y8950_adpcm.no_flags;
  check "repeat: end of sample again a playthrough later"
    (Y8950_adpcm.next_flag a = Some (Eos, eos + (tick * 15)));
  (* the CPU's bytes: buffer ready when the unit takes one *)
  let a = Y8950_adpcm.create () in
  let flags, log = logging () in
  let at = (tick * start) + write_at in
  List.iter (fun (r, v) -> w a ~at r v) [ (0x10, 0x00); (0x11, 0x80) ];
  Y8950_adpcm.write a ~at flags 0x07 0x80;
  check "START sets ADPCM busy" (!log = [ `Set Y8950_adpcm.Pcm_bsy ]);
  check "playing the CPU's bytes: buffer ready when it takes the first"
    (Y8950_adpcm.next_flag a = Some (Buf_rdy, tick * (start + 1)));
  log := [];
  Y8950_adpcm.write a ~at:(tick * (start + 1)) flags 0x0F 0x12;
  check "it is set then, and a byte written clears it" (!log = [ `Reset Y8950_adpcm.Buf_rdy; `Set Buf_rdy ]);
  check "the next byte is taken two nibbles on" (Y8950_adpcm.next_flag a = Some (Buf_rdy, tick * (start + 5)));
  Y8950_adpcm.sync a ~at:(tick * (start + 6)) flags;
  log := [];
  Y8950_adpcm.write a ~at:(tick * (start + 6)) flags 0x07 0x81;
  check "RESET with START: busy, but the unit stops"
    (!log = [ `Set Y8950_adpcm.Pcm_bsy ] && Y8950_adpcm.next_flag a = None)


let modes () =
  let a = Y8950_adpcm.create () in
  let ready mode =
    w a ~at:0 0x07 mode;
    Y8950_adpcm.buffer_ready_on_flag_write a
  in
  check "a write to 04h sets buffer ready idle and moving memory data, not while playing"
    (List.map ready [ 0x00; 0x20; 0x60; 0xA0; 0x80 ] = [ true; true; true; false; false ]);
  (* start after stop: the first nibble is past it *)
  let a = Y8950_adpcm.create () in
  List.iter (fun (r, v) -> w a ~at:0 r v)
    [ (0x09, 0x10); (0x0A, 0x00); (0x0B, 0x01); (0x0C, 0x00); (0x10, 0x00); (0x11, 0x40) ];
  w a ~at:0 0x07 0xA0;
  (* the step starts at 0xC000 and carries at the first sample *)
  check "start after stop: end of sample at the first nibble" (Y8950_adpcm.next_flag a = Some (Eos, tick));
  (* the CPU's bytes never end *)
  let a = Y8950_adpcm.create () in
  let flags, log = logging () in
  List.iter (fun (r, v) -> w a ~at:0 r v) [ (0x0B, 0x00); (0x0C, 0x00); (0x10, 0xFF); (0x11, 0xFF) ];
  Y8950_adpcm.write a ~at:0 flags 0x07 0x80;
  Y8950_adpcm.sync a ~at:(tick * 1000) flags;
  check "playing the CPU's bytes sets no end of sample"
    (List.length !log > 100 && not (List.mem (`Set Y8950_adpcm.Eos) !log))

let roundtrip ~at a =
  let w = State_codec.writer () in
  Y8950_adpcm.write_state w a;
  let s = State_codec.finish w in
  let r = State_codec.reader s in
  let b = Y8950_adpcm.read_state r ~at in
  State_codec.end_of_input r;
  let w' = State_codec.writer () in
  Y8950_adpcm.write_state w' b;
  (s, State_codec.finish w')

let save () =
  (* more than 2^19 nibbles of the CPU's bytes: an 19-bit pointer would
     have left its range *)
  let a = Y8950_adpcm.create () in
  List.iter (fun (r, v) -> w a ~at:0 r v) [ (0x10, 0xFF); (0x11, 0xFF) ];
  w a ~at:0 0x07 0x80;
  let at = tick * ((1 lsl 19) + 1000) in
  Y8950_adpcm.sync a ~at Y8950_adpcm.no_flags;
  (match roundtrip ~at a with
   | s, s' -> check "a long playback of the CPU's bytes saves and loads" (s = s')
   | exception State_codec.Invalid_state e -> check ("long playback: " ^ e) false);
  (* a unit run past the machine's T-state is refused *)
  match roundtrip ~at:(at - tick) a with
  | _ -> check "a unit ahead of the machine is refused" false
  | exception State_codec.Invalid_state _ -> ()

let () =
  openmsx ();
  memory ();
  playback ();
  modes ();
  save ();
  if !failures > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failures;
    exit 1
  end
  else print_endline "y8950_adpcm_test: all pass"
