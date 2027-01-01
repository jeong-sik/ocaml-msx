(* A reader for openMSX's softwaredb.xml that keeps only what picks a mapper: a
   ROM's SHA-1 and its type. The rules follow openMSX RomDatabase.cc DBParser,
   which reads two shapes. Since openMSX 22 a <software> holds <rom> tags with
   the hash and the type as attributes. Before, it held <dump> tags, each with a
   <rom> or <megarom> whose <type>, <start> and <hash> are elements. A ROM
   without a usable hash is dropped. Everything else (titles, remarks,
   <original>) is skipped over without being read. *)

type kind = Mapper of Msx.cart_mapper | Not_emulated of string | Untyped

type t = { table : (string, kind) Hashtbl.t; entries : int; skipped : int }

let entries t = t.entries
let skipped t = t.skipped
let sha1_hex_len = 40

(* openMSX RomInfo.cc names and aliases, lowercased, for the types this
   emulator has. KoeiSRAM8 and KoeiSRAM32 both land on the one Koei mapper,
   whose 32KB of battery RAM covers either: the database has no KoeiSRAM8
   dump. *)
let kind_of_name name =
  match String.lowercase_ascii name with
  | "ascii8" | "4" -> Mapper Ascii8
  | "ascii16" | "5" -> Mapper Ascii16
  | "konami" | "konami4" | "3" -> Mapper Konami
  | "konamiscc" | "scc" | "konami5" | "2" -> Mapper Konami_scc
  | "koeisram8" | "koeisram32" -> Mapper (Ascii8_sram Koei)
  | "ascii8sram2" -> Mapper (Ascii8_sram Ascii8_2kb)
  | "ascii8sram8" -> Mapper (Ascii8_sram Ascii8_8kb)
  | "wizardry" -> Mapper (Ascii8_sram Wizardry)
  | "ascii16sram2" | "hydlide2" -> Mapper (Ascii16_sram Ascii16_2kb)
  | "ascii16sram8" -> Mapper (Ascii16_sram Ascii16_8kb)
  | "8kb" | "0" | "generickonami" -> Mapper Generic8
  | "16kb" | "1" -> Mapper Generic16
  | "r-type" | "rtype" -> Mapper R_type
  | "harryfox" -> Mapper Harry_fox
  | "crossblaim" -> Mapper Cross_blaim
  | "wonderkid" -> Mapper Wonder_kid
  | "superloderunner" -> Mapper Super_lode_runner
  | "majutsushi" -> Mapper Majutsushi
  | "neo-8" | "neo8" -> Mapper Neo8
  | "neo-16" | "neo16" -> Mapper Neo16
  | "mirrored" | "64kb" | "plain" -> Mapper (Plain (Mirrored Header))
  | "mirrored0000" -> Mapper (Plain (Mirrored At_0000))
  | "mirrored4000" -> Mapper (Plain (Mirrored At_4000))
  | "mirrored8000" -> Mapper (Plain (Mirrored At_8000))
  | "mirroredc000" -> Mapper (Plain (Mirrored At_c000))
  | "normal" -> Mapper (Plain (Normal Header))
  | "normal0000" | "0x0000" -> Mapper (Plain (Normal At_0000))
  | "normal4000" | "0x4000" -> Mapper (Plain (Normal At_4000))
  | "normal8000" | "0x8000" | "rombas" -> Mapper (Plain (Normal At_8000))
  | "normalc000" | "0xc000" -> Mapper (Plain (Normal At_c000))
  | "page0" -> Mapper (Plain (Pages Page0))
  | "page1" -> Mapper (Plain (Pages Page1))
  | "page01" -> Mapper (Plain (Pages Page01))
  | "page2" -> Mapper (Plain (Pages Page2))
  | "page12" -> Mapper (Plain (Pages Page12))
  | "page012" -> Mapper (Plain (Pages Page012))
  | "page3" -> Mapper (Plain (Pages Page3))
  | "page23" -> Mapper (Plain (Pages Page23))
  | "page123" -> Mapper (Plain (Pages Page123))
  | "page0123" -> Mapper (Plain (Pages Page0123))
  | _ -> Not_emulated name

exception Malformed of string

let is_hex c = match c with '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true | _ -> false

(* A SHA-1 as the database writes it: 40 hex digits, any case. *)
let hash_of_text s =
  if String.length s = sha1_hex_len && String.for_all is_hex s then
    Some (String.lowercase_ascii s)
  else None

(* Does [sub] start at [i] in [s]? *)
let at s i sub =
  let m = String.length sub in
  i + m <= String.length s && String.sub s i m = sub

(* The index just past the first [close] at or after [i]. *)
let past s i close what =
  let n = String.length s and m = String.length close in
  let rec go j =
    if j + m > n then raise (Malformed (Printf.sprintf "%s at %d never closes" what i))
    else if s.[j] = close.[0] && at s j close then j + m
    else go (j + 1)
  in
  go i

type tag = {
  name : string;
  attributes : (string * string) list;
  closed : bool; (* ends in "/>" *)
  next : int; (* the index past its '>' *)
}

let is_space c = match c with ' ' | '\t' | '\n' | '\r' -> true | _ -> false
let is_name_char c = not (is_space c || List.mem c [ '/'; '>'; '='; '"'; '\'' ])

(* The tag whose name starts at [i]. A quoted value may hold a '>'. *)
let read_tag s i =
  let n = String.length s in
  let malformed what = raise (Malformed (Printf.sprintf "tag at %d %s" i what)) in
  let rec skip p j = if j < n && p s.[j] then skip p (j + 1) else j in
  let name_end = skip is_name_char i in
  let name = String.sub s i (name_end - i) in
  let rec rest attributes j =
    let j = skip is_space j in
    if j >= n then malformed "never closes"
    else if s.[j] = '>' then { name; attributes; closed = false; next = j + 1 }
    else if at s j "/>" then { name; attributes; closed = true; next = j + 2 }
    else begin
      let key_end = skip is_name_char j in
      let equals = skip is_space key_end in
      if key_end = j || not (at s equals "=") then malformed "has an attribute without a value";
      let quote = skip is_space (equals + 1) in
      if not (at s quote "\"" || at s quote "'") then malformed "has a value without quotes";
      match String.index_from_opt s (quote + 1) s.[quote] with
      | None -> malformed "has a value that never closes"
      | Some e ->
        let value = String.sub s (quote + 1) (e - quote - 1) in
        rest ((String.sub s j (key_end - j), value) :: attributes) (e + 1)
    end
  in
  rest [] name_end

(* The text from [i] up to the next tag, trimmed. *)
let text s i =
  let j = match String.index_from_opt s i '<' with Some j -> j | None -> String.length s in
  String.trim (String.sub s i (j - i))

(* A <rom> or <megarom> of a <dump>: a <rom> with no <type> is "Mirrored", a
   <megarom> has to name one. *)
type rom = { typ : string option; start : string; hash : string option }

(* Where the reader is; a [Dump] has its ROM's type and hash once the rom
   closes. A <type>, <start> or <hash> outside a dump's rom is not read. *)
type place = Outside | Dump of (kind * string) option | Rom of rom

let kind_of_type = function None -> Untyped | Some name -> kind_of_name name

(* openMSX DBParser: the four characters after the "0x" of a six-character start
   go behind "Mirrored" or "Normal", as in "Normal4000". *)
let rom_kind { typ; start; hash = _ } =
  kind_of_type
    (match typ with
     | Some (("Mirrored" | "Normal") as name)
       when String.length start = 6 && String.starts_with ~prefix:"0x" start ->
       Some (name ^ String.sub start 2 4)
     | Some _ | None -> typ)

let parse xml =
  let table = Hashtbl.create 8192 in
  let kept = ref 0 and dropped = ref 0 and place = ref Outside in
  let keep = function
    | Some (kind, hash) when not (Hashtbl.mem table hash) ->
      Hashtbl.add table hash kind;
      incr kept
    | Some _ | None -> incr dropped
  in
  let open_tag { name; attributes; next; closed = _ } =
    match (!place, name) with
    | Outside, "dump" -> place := Dump None
    | Outside, "rom" ->
      let kind = kind_of_type (List.assoc_opt "type" attributes) in
      keep
        (Option.map
           (fun hash -> (kind, hash))
           (Option.bind (List.assoc_opt "sha1" attributes) hash_of_text))
    | Dump _, "rom" -> place := Rom { typ = Some "Mirrored"; start = ""; hash = None }
    | Dump _, "megarom" -> place := Rom { typ = None; start = ""; hash = None }
    | Rom r, "type" -> place := Rom { r with typ = Some (text xml next) }
    | Rom r, "start" -> place := Rom { r with start = text xml next }
    | Rom r, "hash" -> (
      match hash_of_text (text xml next) with
      | Some _ as hash -> place := Rom { r with hash }
      (* openMSX skips a bad hash and keeps what the dump had. *)
      | None -> ())
    | (Outside | Dump _ | Rom _), _ -> ()
  in
  let close_tag name =
    match (!place, name) with
    | Rom r, ("rom" | "megarom") ->
      place := Dump (Option.map (fun hash -> (rom_kind r, hash)) r.hash)
    | Dump rom, "dump" ->
      keep rom;
      place := Outside
    | (Outside | Dump _ | Rom _), _ -> ()
  in
  (* Reads up to </softwaredb>. A file that ends before it was cut short, and the
     ROMs after the cut would pass for ones the database does not list. *)
  let rec scan i =
    match String.index_from_opt xml i '<' with
    | None -> raise (Malformed "it ends before </softwaredb>")
    | Some i ->
      if at xml i "<!--" then scan (past xml (i + 4) "-->" "comment")
      else if at xml i "<![CDATA[" then scan (past xml (i + 9) "]]>" "CDATA")
      else if at xml i "<?" then scan (past xml (i + 2) "?>" "declaration")
      else if at xml i "<!" then scan (past xml (i + 2) ">" "declaration")
      else if at xml i "</" then begin
        let tag = read_tag xml (i + 2) in
        if tag.name <> "softwaredb" then begin
          close_tag tag.name;
          scan tag.next
        end
      end
      else begin
        let tag = read_tag xml (i + 1) in
        open_tag tag;
        if tag.closed then close_tag tag.name;
        scan tag.next
      end
  in
  match scan 0 with
  | () when !kept = 0 -> Error "no ROM with a SHA-1 in it"
  | () -> Ok { table; entries = !kept; skipped = !dropped }
  | exception Malformed m -> Error m

let find t rom = Hashtbl.find_opt t.table (Sha1.hex rom)
