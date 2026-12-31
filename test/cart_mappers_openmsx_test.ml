(* A cartridge shows here what it shows on openMSX. cart_mappers_openmsx.py
   had a program there write to each cartridge and read its slot after every
   write; the writes and what it read are in cart_mappers_openmsx.txt. The
   same writes are made here, and halfway the machine is saved and restored. *)

let recording = "cart_mappers_openmsx.txt"
let bank = 0x2000
let marks = [ (0x100, 0); (0x900, 0x80) ]  (* where a bank has its number, the bits turned over *)
let slots_port = 0xa8
let all_in_cart_slot = 0xaa

type write = { address : int; value : int; slots : int }
(* [tail]: the bytes past the last whole bank *)
type cart = { name : string; banks : int; tail : int; steps : (write option * string list) list }

let hex s = int_of_string ("0x" ^ s)

let step line =
  match List.filter (( <> ) "") (String.split_on_char ' ' line) with
  | "reset" :: pages -> (None, pages)
  | address :: value :: slots :: pages ->
    (Some { address = hex address; value = hex value; slots = hex slots }, pages)
  | _ -> failwith (recording ^ ": " ^ line)

let carts =
  let add carts line =
    if line.[0] = '#' then carts
    else if line.[0] = ' ' then
      match carts with
      | cart :: others -> { cart with steps = step line :: cart.steps } :: others
      | [] -> failwith (recording ^ ": a step with no cartridge before it")
    else
      match String.split_on_char ' ' line with
      | [ name; banks ] -> { name; banks = int_of_string banks; tail = 0; steps = [] } :: carts
      | [ name; banks; tail ] ->
        { name; banks = int_of_string banks; tail = hex tail; steps = [] } :: carts
      | _ -> failwith (recording ^ ": " ^ line)
  in
  In_channel.with_open_text recording In_channel.input_lines
  |> List.fold_left add []
  |> List.rev_map (fun cart -> { cart with steps = List.rev cart.steps })

let rom { banks; tail; name = _; steps = _ } =
  let image = Bytes.make ((banks + 1) * bank) '\000' in
  for n = 0 to banks do
    List.iter (fun (mark, flip) -> Bytes.set_uint8 image ((n * bank) + mark) (n lxor flip)) marks
  done;
  Bytes.sub_string image 0 ((banks * bank) + tail)

let shown t =
  Msx.port_out t slots_port all_in_cart_slot;
  List.init 8 (fun page ->
      String.concat ""
        (List.map (fun (mark, _) -> Printf.sprintf "%02x" (Msx.mem_read t ((page * bank) + mark))) marks))

(* The recording has "--" for a byte openMSX itself has no answer for. *)
let same_page expected here =
  expected = here
  || (String.ends_with ~suffix:"--" expected && String.sub expected 0 2 = String.sub here 0 2)

let restored t =
  match Msx.restore ~state:(Msx.serialize t) with Ok copy -> copy | Error e -> failwith e

(* The first step that shows something else, if any *)
let difference cart =
  let mapper =
    match Rom_db.kind_of_name cart.name with
    | Mapper mapper -> mapper
    | Not_emulated _ | Untyped -> failwith (cart.name ^ " is not emulated")
  in
  let t = Msx.create ~machine:{ Msx.ram_kb = 64; vram_kb = 128; roms = [ ""; ""; "" ] } in
  Msx.load_cartridge ~mapper t (rom cart);
  let halfway = List.length cart.steps / 2 in
  let rec go t n = function
    | [] -> None
    | (write, expected) :: rest ->
      let t = if n = halfway then restored t else t in
      Option.iter
        (fun { address; value; slots } ->
          Msx.port_out t slots_port slots;
          Msx.mem_write t address value)
        write;
      let here = shown t in
      if List.for_all2 same_page expected here then go t (n + 1) rest
      else
        Some
          (Printf.sprintf "%s, %d banks and %d bytes, step %d%s\n  openMSX %s\n  here    %s" cart.name cart.banks
             cart.tail n
             (match write with
              | Some { address; value; _ } -> Printf.sprintf ", %02x to %04x" value address
              | None -> ", at reset")
             (String.concat " " expected) (String.concat " " here))
  in
  go t 0 cart.steps

let () =
  if carts = [] then failwith (recording ^ " is empty");
  let wrong = List.filter_map difference carts in
  List.iter prerr_endline wrong;
  if wrong <> [] then
    failwith
      (Printf.sprintf "%d of %d cartridges differ from openMSX" (List.length wrong) (List.length carts));
  Printf.printf "cart_mappers_openmsx_test: %d cartridges ok\n" (List.length carts)
