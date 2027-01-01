type t =
  | Memory
  | Cartridge
  | Cartridge_by_name
  | Cartridge_dac
  | Disk
  | Fdc
  | Fdc_timed
  | Ppi
  | Psg
  | Bdos
  | Slot_returns
  | Slot_return_targets
  | Z80
  | Z80_irq_window
  | Z80_memptr
  | Vdp
  | Vdp_blink
  | Vdp_adjust
  | Vdp_frame
  | Vdp_waiting
  | Vdp_sprites
  | Vdp_command_time
  | Vdp_engine
  | Cassette
  | Rtc
  | Msx_music
  | Scc
  | Slot1
  | Msx_audio
  | Moonsound

type when_absent = Refuse | Fill | From of t

let name = function
  | Memory -> "memory"
  | Cartridge -> "cartridge"
  | Cartridge_by_name -> "cartridge-by-name"
  | Cartridge_dac -> "cartridge-dac"
  | Disk -> "disk"
  | Fdc -> "fdc"
  | Fdc_timed -> "fdc-timed"
  | Ppi -> "ppi"
  | Psg -> "psg"
  | Bdos -> "bdos"
  | Slot_returns -> "slot-returns"
  | Slot_return_targets -> "slot-return-targets"
  | Z80 -> "z80"
  | Z80_irq_window -> "z80-irq-window"
  | Z80_memptr -> "z80-memptr"
  | Vdp -> "vdp"
  | Vdp_blink -> "vdp-blink"
  | Vdp_adjust -> "vdp-adjust"
  | Vdp_frame -> "vdp-frame"
  | Vdp_waiting -> "vdp-waiting"
  | Vdp_sprites -> "vdp-sprites"
  | Vdp_command_time -> "vdp-command-time"
  | Vdp_engine -> "vdp-engine"
  | Cassette -> "cassette"
  | Rtc -> "rtc"
  | Msx_music -> "msx-music"
  | Scc -> "scc"
  | Slot1 -> "slot1"
  | Msx_audio -> "msx-audio"
  | Moonsound -> "moonsound"

let all =
  [ Memory; Cartridge_by_name; Cartridge_dac; Disk; Fdc_timed; Ppi; Psg; Bdos; Slot_returns; Slot_return_targets; Z80;
    Z80_irq_window; Z80_memptr; Vdp; Vdp_blink; Vdp_frame; Vdp_waiting; Vdp_sprites; Vdp_engine; Cassette; Rtc; Msx_music; Scc; Slot1; Msx_audio;
    Moonsound ]

let when_absent = function
  (* The sections of the first sectioned format: every state has them. *)
  | Memory | Cartridge | Disk | Fdc | Ppi | Psg | Bdos | Slot_returns | Z80 | Vdp | Cassette
  | Rtc | Msx_music | Scc | Slot1 | Msx_audio | Moonsound -> Refuse
  (* Sections added since *)
  | Slot_return_targets | Z80_irq_window | Z80_memptr | Vdp_blink | Vdp_adjust | Vdp_waiting | Vdp_sprites
  | Vdp_command_time | Cartridge_dac -> Fill
  | Cartridge_by_name -> From Cartridge
  | Fdc_timed -> From Fdc
  | Vdp_frame -> From Vdp_adjust
  | Vdp_engine -> From Vdp_command_time

let write body =
  let w = State_codec.writer () in
  List.iter
    (fun s ->
      let b = State_codec.writer () in
      body s b;
      State_codec.put_bytes w (Bytes.of_string (name s));
      State_codec.put_writer w b)
    all;
  State_codec.finish w

type contents = (t * State_codec.reader) list

(* A section and the older ones a state may hold in its place, newest first. *)
let rec line s =
  s :: (match when_absent s with From older -> line older | Refuse | Fill -> [])

let of_name n = List.find_opt (fun s -> String.equal (name s) n) (List.concat_map line all)

let missing s = Printf.sprintf "MSX state has no section %S" (name s)

(* What the state holds of a section's line: at most one, and none only
   where the oldest of the line may be left out. *)
let held_of_line contents s =
  match List.filter (fun s -> List.mem_assoc s contents) (line s) with
  | [ one ] -> Some one
  | one :: other :: _ ->
    State_codec.fail
      (Printf.sprintf "MSX state has section %S and %S, which it replaces" (name one) (name other))
  | [] ->
    let rec oldest s = match when_absent s with
      | From older -> oldest older
      | Refuse -> State_codec.fail (missing s)
      | Fill -> None
    in
    oldest s

let held contents = List.filter_map (held_of_line contents) all

let read r =
  let rec sections contents =
    if State_codec.remaining r = 0 then contents
    else begin
      let n = Bytes.to_string (State_codec.get_bytes r) in
      let body = State_codec.get_reader r in
      match of_name n with
      | None ->
        State_codec.fail (Printf.sprintf "MSX state has section %S; this build does not know it" n)
      | Some s when List.mem_assoc s contents ->
        State_codec.fail (Printf.sprintf "MSX state has section %S twice" n)
      | Some s -> sections ((s, body) :: contents)
    end
  in
  let contents = sections [] in
  let (_ : t list) = held contents in
  contents

let decode contents s f =
  match List.assoc_opt s contents with
  | None -> State_codec.fail (missing s)
  | Some r ->
    (try
       let v = f r in
       State_codec.end_of_input r;
       v
     with State_codec.Invalid_state m ->
       State_codec.fail (Printf.sprintf "section %S: %s" (name s) m))
