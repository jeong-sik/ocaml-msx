(* S#2 HR (bit 5) and VR (bit 6) follow the beam instead of reading 1 for
   ever (issue #60). A loop that waits for HR or VR to drop never ended, and
   Europa Sensen's intro, which polls HR before it writes the VDP, never drew
   a frame.

   Expected values come from openMSX VDP.cc peekStatusReg case 2 and
   VDP.hh getHR: HR is 1 for HBLANK_LEN_GFX = 312 ticks after the right
   border, tick 1282 of a line (404 = HBLANK_LEN_TXT after 1254 in the text
   modes), a Z80 cycle being 6 VDP ticks. Everything goes through the 0x99
   port the Z80 sees. *)

let failures = ref 0

let check name cond =
  if not cond then begin
    incr failures;
    Printf.eprintf "FAIL %s\n%!" name
  end

let cycles_per_line = 228
let visible_lines = 192
let lines_per_frame = 262

let set_reg v r n =
  Vdp.io_write v ~port:0x99 n;
  Vdp.io_write v ~port:0x99 (0x80 lor r)

(* S#2 at the current beam position. The VBlank interrupt selects S#0 again,
   so each read selects S#2 first. *)
let s2 v =
  set_reg v 15 2;
  Vdp.io_read v ~port:0x99

let hr v = s2 v land 0x20 <> 0
let vr v = s2 v land 0x40 <> 0

(* Move the beam to [line], [cycle] from the frame start. *)
let beam v ~line ~cycle =
  let cur_line, cur_cycle = Vdp.line_now v in
  let delta =
    ((line - cur_line + lines_per_frame) mod lines_per_frame) * cycles_per_line
    + cycle - cur_cycle
  in
  let delta = if delta < 0 then delta + (lines_per_frame * cycles_per_line) else delta in
  ignore (Vdp.advance v ~cycles:delta)

let () =
  let hr_is_high v (first, last) name =
    List.iter
      (fun (line, cycle, high) ->
        beam v ~line ~cycle;
        check (Printf.sprintf "%s: HR in cycle %d" name cycle) (hr v = high))
      [ (10, last, true); (10, last + 1, false); (10, first - 1, false); (10, first, true);
        (10, cycles_per_line - 1, true); (11, 0, true) ]
  in
  hr_is_high (Vdp.create ()) (214, 37) "graphic";
  let v = Vdp.create () in
  set_reg v 1 0x10;
  hr_is_high v (209, 48) "text";
  (* VR: low in the display, high from the left border of the line after it,
     tick 202, to that of the last line of the frame. *)
  let v = Vdp.create () in
  beam v ~line:0 ~cycle:100;
  check "VR is low on the first display line" (not (vr v));
  beam v ~line:(visible_lines - 1) ~cycle:200;
  check "VR is low on the last display line" (not (vr v));
  beam v ~line:visible_lines ~cycle:33;
  check "VR and F are low before the border" (not (vr v) && Vdp.status0 v land 0x80 = 0);
  beam v ~line:visible_lines ~cycle:34;
  check "VR and F rise at the border" (vr v && Vdp.status0 v land 0x80 <> 0);
  beam v ~line:(lines_per_frame - 1) ~cycle:33;
  check "VR is high until the border of the last line" (vr v);
  beam v ~line:(lines_per_frame - 1) ~cycle:34;
  check "VR drops at the border of the last line" (not (vr v));
  check "bits 3-2 read 1" (s2 v land 0x0c = 0x0c);
  check "BD reads 0 until a SRCH finds its border" (s2 v land 0x10 = 0);
  if !failures > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failures;
    exit 1
  end
  else print_endline "vdp_s2_retrace_test: all pass"
