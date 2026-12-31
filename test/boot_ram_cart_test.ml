(* boot.exe refuses --ram-cart with --disk or --cart. With a RAM cart in
   slot 2, C-BIOS puts its system area (pages 2 and 3) in the cart; the
   disk warm-up replay then moves those pages to slot 3-2 and the CPU
   loops on RST 38h. The ROMs are empty files: the refusal comes before
   the machine runs, and a run without the clash needs no BIOS code. *)

let failures = ref 0

let check name cond =
  if not cond then begin
    incr failures;
    Printf.eprintf "FAIL %s\n%!" name
  end

let read path = In_channel.with_open_bin path In_channel.input_all

let () =
  let boot = Sys.argv.(1) in
  let dir = Filename.temp_dir "boot_ram_cart" "" in
  List.iter
    (fun f -> Out_channel.with_open_bin (Filename.concat dir f) ignore)
    [ "cbios_main_msx2.rom"; "cbios_logo_msx2.rom"; "cbios_sub.rom" ];
  let err = Filename.concat dir "stderr" in
  let run args =
    let code =
      Sys.command
        (Filename.quote_command boot ~stdout:Filename.null ~stderr:err
           ([ "--roms"; dir; "--no-msx-music"; "--frames"; "1" ] @ args))
    in
    (code, read err)
  in
  let refusal = "--ram-cart takes slot 2: it cannot be used with --cart or --disk" in
  let contains s sub =
    let n = String.length sub in
    let rec go i = i + n <= String.length s && (String.sub s i n = sub || go (i + 1)) in
    go 0
  in
  let code, msg = run [ "--ram-cart" ] in
  check (Printf.sprintf "--ram-cart alone runs (exit %d)" code) (code = 0 && not (contains msg refusal));
  let code, msg = run [ "--ram-cart"; "--disk"; Filename.concat dir "game.dsk"; "--disk-warm" ] in
  check (Printf.sprintf "--ram-cart with --disk --disk-warm is refused (exit %d)" code) (code <> 0 && contains msg refusal);
  let code, msg = run [ "--ram-cart"; "--cart"; Filename.concat dir "game.rom" ] in
  check (Printf.sprintf "--ram-cart with --cart is refused (exit %d)" code) (code <> 0 && contains msg refusal);
  Array.iter (fun f -> Sys.remove (Filename.concat dir f)) (Sys.readdir dir);
  Sys.rmdir dir;
  if !failures > 0 then begin
    Printf.eprintf "%d failure(s)\n" !failures;
    exit 1
  end
  else print_endline "boot_ram_cart_test: all pass"
