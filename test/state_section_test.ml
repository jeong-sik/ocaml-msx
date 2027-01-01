(* The sectioned save format (docs/rfc/0001-save-state-sections.md, 6). *)

let check name cond = if not cond then failwith name
let name = State_section.name

let error state = match Msx.restore ~state with Ok _ -> "restored" | Error e -> e

let expect what expected state =
  let got = error state in
  if got <> expected then failwith (Printf.sprintf "%s: %S, not %S" what got expected)

let bare () = Msx.create ~machine:{ Msx.ram_kb = 64; vram_kb = 128; roms = [ ""; ""; "" ] }

let tape =
  let header = "\x1F\xA6\xDE\xBA\xCC\x13\x7D\x74" in
  header ^ String.make 10 '\xD0' ^ "GAME  " ^ header ^ "\x00\x90\x05\x90\x00\x90\x3e\x41\xc9\x00\xff"

(* Every section with something in it *)
let loaded () =
  let t = bare () in
  Msx.load_cartridge ~mapper:Msx.Konami_scc t (String.make 0x20000 '\x42');
  Msx.load_disk ~interface_rom:true t (String.make 737280 '\x24');
  (match Msx.insert_cassette t tape with Ok () -> () | Error e -> failwith e);
  Msx.insert_pac t (Pac.create ());
  Msx.insert_msx_audio t;
  Msx.insert_moonsound t;
  Msx.step t ~frames:2;
  t

let machines = [ ("a bare machine", bare ()); ("a loaded machine", loaded ()) ]

(* The sections a state may have been saved without: what the machine then
   has in one, and another body that a restored machine must keep. *)
let added : (State_section.t * (string * string)) list =
  [ (* no call is pending, so nothing else fits these machines:
       dos1_kernel_test saves one in a call *)
    (Slot_return_targets, Save_formats.(int 0, int 0));
    (* these machines have no DAC, so nothing else fits them: cart_dac_test
       saves one that has *)
    (Cartridge_dac, Save_formats.(int 0, int 0));
    (* whether the last instruction was LD A,I or LD A,R *)
    (Z80_irq_window, ("\000", "\001"));
    (* MEMPTR, as at power-on *)
    (Z80_memptr, Save_formats.(int 0xffff, int 0x1234));
    (* the blink is ON, the frames left of its period, the field is odd: as in
       a new VDP, for R#13 is 0 in both machines *)
    (Vdp_blink, Save_formats.("\000" ^ int 0 ^ "\001", "\001" ^ int 25 ^ "\000"));
    (* no register was written since the last line began; blanking waits *)
    (Vdp_waiting, Save_formats.(int 0, int 1 ^ int 1 ^ int 0x40));
    (* no sprites have met *)
    (Vdp_sprites, Save_formats.("\000\000" ^ int 0 ^ int 0, "\000\001" ^ int 66 ^ int 107)) ]

(* The sections that took the place of an older one: a body of the older
   that says of the machine what the newer's body does. *)
let replaced : (State_section.t * (string -> string)) list =
  [ (Cartridge_by_name, Save_formats.numbered_cartridge);
    (* no program has used the drive; state_fdc_test has one that did *)
    (Fdc_timed, fun _ -> Save_formats.(fdc_body fdc_at_power_on));
    (* how far down this picture is, and no place yet for the next *)
    (Vdp_frame, fun _ -> Save_formats.(int 0 ^ "\000"));
    (* the command, the ticks before its first unit, the units to go: none
       runs; vdp_engine_test has one that did *)
    (Vdp_engine, fun _ -> Save_formats.(int 0 ^ int 0 ^ int 0)) ]

(* The section [s] with its body changed *)
let edit s f =
  List.map (fun (n, body) -> if n = name s then (n, f body) else (n, body))

let () =
  let names = List.map name State_section.all in
  check "no two sections share a name"
    (List.length (List.sort_uniq String.compare names) = List.length names);
  List.iter
    (fun (machine, t) ->
      let state = Msx.serialize t in
      let sections = Save_formats.sections state in
      let forged f = Save_formats.of_sections (f sections) in
      check (machine ^ ": the forging gives the state back") (forged Fun.id = state);
      check (machine ^ " is saved with every section") (List.map fst sections = names);
      let same what state =
        match Msx.restore ~state with
        | Ok r -> check (machine ^ ": " ^ what) (Msx.serialize r = Msx.serialize t)
        | Error e -> failwith (Printf.sprintf "%s: %s: %s" machine what e)
      in
      let gives what expected state =
        match Msx.restore ~state with
        | Ok r -> check what (Msx.serialize r = expected)
        | Error e -> failwith (Printf.sprintf "%s: %s" what e)
      in
      same "round trip" state;
      same "sections in another order" (forged List.rev);
      List.iter
        (fun s ->
          let n = name s in
          let what = Printf.sprintf "%s, section %s" machine n in
          (match State_section.when_absent s with
           | Refuse ->
             expect (what ^ " left out") (Printf.sprintf "MSX state has no section %S" n)
               (forged (List.filter (fun (other, _) -> other <> n)))
           | Fill ->
             let filled, other =
               match List.assoc_opt s added with
               | Some bodies -> bodies
               | None -> failwith (what ^ ": no test for what fills it")
             in
             let having body = forged (edit s (fun _ -> body)) in
             gives (what ^ " left out") (having filled)
               (forged (List.filter (fun (other, _) -> other <> n)));
             gives (what ^ " with another body") (having other) (having other)
           | From older ->
             let body =
               match List.assoc_opt s replaced with
               | Some older_body -> older_body (List.assoc n sections)
               | None -> failwith (what ^ ": no test for the section it replaces")
             in
             let old = name older in
             (* the older section's bodies in this one's place *)
             let before bodies =
               forged
                 (List.concat_map (fun (m, b) ->
                      if m = n then List.map (fun b -> (old, b)) bodies else [ (m, b) ]))
             in
             gives (Printf.sprintf "%s, from section %s" what old) state (before [ body ]);
             (let neither = what ^ " and the older one left out" in
              match State_section.when_absent older with
              | Refuse ->
                expect neither (Printf.sprintf "MSX state has no section %S" old) (before [])
              | Fill -> gives neither state (before [])
              | From _ -> failwith (what ^ ": no test for a line of three sections"));
             expect (what ^ " beside the older one")
               (Printf.sprintf "MSX state has section %S and %S, which it replaces" n old)
               (forged (fun all -> all @ [ (old, body) ]));
             expect (what ^ ", the older one a byte longer")
               (Printf.sprintf "section %S: trailing data in MSX state" old)
               (before [ body ^ "\000" ]);
             expect (what ^ ", the older one a byte shorter")
               (Printf.sprintf "section %S: truncated MSX state" old)
               (before [ String.sub body 0 (String.length body - 1) ]));
          expect (what ^ " twice") (Printf.sprintf "MSX state has section %S twice" n)
            (forged (fun all -> all @ List.filter (fun (other, _) -> other = n) all));
          (* Another build's section, as long as this one's: before the
             names, two builds could read each other's state by its length. *)
          let other = n ^ "-of-another-build" in
          expect (what ^ " from another build")
            (Printf.sprintf "MSX state has section %S; this build does not know it" other)
            (forged (List.map (fun (m, body) -> ((if m = n then other else m), body))));
          expect (what ^ " a byte longer")
            (Printf.sprintf "section %S: trailing data in MSX state" n)
            (forged (edit s (fun body -> body ^ "\000")));
          expect (what ^ " a byte shorter") (Printf.sprintf "section %S: truncated MSX state" n)
            (forged (edit s (fun body -> String.sub body 0 (String.length body - 1)))))
        State_section.all)
    machines;
  expect "no sections at all" "MSX state has no section \"memory\"" (Save_formats.of_sections []);
  let state = Msx.serialize (bare ()) in
  let cut n =
    let p = Save_formats.payload state in
    Save_formats.wrap ~version:State_codec.format (String.sub p 0 (String.length p - n))
  in
  check "a payload that ends inside a section is refused" (error (cut 1) <> "restored");
  check "a payload that ends inside a section's length is refused"
    (let _, last = List.nth (Save_formats.sections state) (List.length State_section.all - 1) in
     error (cut (String.length last + 4)) = "truncated MSX state");
  print_endline "state_section_test: ok"
