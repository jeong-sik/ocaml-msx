(* C-BIOS 부트 하네스. ROM 세 개를 싣고 프레임을 돌린 뒤 화면을 PPM 으로
   덤프한다. 판정 재료: 실행 후 PC·VDP 레지스터·VRAM 체크섬·화면이
   검정이 아닌 픽셀 수. *)

let rom_dir = ref "roms/cbios/cbios-0.29a/roms"
let frames = ref 60
let out_prefix = ref "/tmp/msxboot"
let vlog = ref false
let watch_mem = ref ""
let cart = ref ""
let disk = ref ""
let ram_cart = ref false
let disk_warm = ref false
let rtc_time = ref ""
let disk_real = ref false
let cart_mapper = ref ""
let cart_sram = ref ""
let rom_mappers = List.filter Msx.takes_rom Msx.mappers
let rom_db = ref ""
let tap_space : int list ref = ref []
let tap_keys : (int * Msx.key) list ref = ref []
let tap_key_spec = ref ""

(* --swap-disk F:PATH puts another disk image in the drive at frame F, the way
   a player does when a game asks for its second disk. *)
let swaps : (int * string) list ref = ref []

let parse_swap spec =
  match String.index_opt spec ':' with
  | Some i ->
    (int_of_string (String.sub spec 0 i),
     String.sub spec (i + 1) (String.length spec - i - 1))
  | None -> Printf.ksprintf failwith "bad --swap-disk %s (F:PATH)" spec
let cas = ref ""

(* --type F:TEXT presses each character for [type_hold] frames, one
   character every [type_period] frames from frame F. A capital letter or
   a shifted character presses SHIFT with its key (international layout);
   CR or LF is RETURN.
   The BIOS reads the keyboard every third interrupt, 3.6 frames apart at
   50 Hz, so a press and a release each last longer than that. *)
let type_period = 10
let type_hold = 5
let typed : (int * Msx.key * bool) list ref = ref []

let shifted =
  [ ('!', '1'); ('@', '2'); ('#', '3'); ('$', '4'); ('%', '5'); ('^', '6');
    ('&', '7'); ('*', '8'); ('(', '9'); (')', '0'); ('_', '-'); ('+', '=');
    ('|', '\\'); ('{', '['); ('}', ']'); (':', ';'); ('"', '\''); ('~', '`');
    ('<', ','); ('>', '.'); ('?', '/') ]

let keys_of_char = function
  | '\r' | '\n' -> [ Msx.Return ]
  | 'A' .. 'Z' as c -> [ Msx.Shift; Msx.Char c ]
  | c -> (
    match List.assoc_opt c shifted with
    | Some base -> [ Msx.Shift; Msx.Char base ]
    | None -> [ Msx.Char c ])

let parse_type spec =
  match String.index_opt spec ':' with
  | None -> Printf.ksprintf failwith "bad --type %s: expected F:TEXT" spec
  | Some i ->
    let start = int_of_string (String.sub spec 0 i) in
    let text = String.sub spec (i + 1) (String.length spec - i - 1) in
    List.concat
      (List.mapi
         (fun n c ->
           let f = start + (n * type_period) in
           let keys = keys_of_char c in
           List.map (fun k -> (f, k, true)) keys
           @ List.map (fun k -> (f + type_hold, k, false)) keys)
         (List.of_seq (String.to_seq text)))

let key_of_name = function
  | "up" -> Msx.Up | "down" -> Msx.Down
  | "left" -> Msx.Left | "right" -> Msx.Right
  | "space" -> Msx.Space | "esc" -> Msx.Esc
  | "return" -> Msx.Return | "backspace" -> Msx.Backspace
  | "select" -> Msx.Select
  | "shift" -> Msx.Shift | "ctrl" -> Msx.Ctrl | "graph" -> Msx.Graph
  | "trigger_a" -> Msx.Trigger_a | "trigger_b" -> Msx.Trigger_b
  | "f1" -> Msx.Function 1 | "f2" -> Msx.Function 2
  | "f3" -> Msx.Function 3 | "f4" -> Msx.Function 4
  | "f5" -> Msx.Function 5
  | other -> Printf.ksprintf failwith "unknown --tap-key name %s" other

let parse_tap_keys spec =
  List.map
    (fun pair ->
      match String.split_on_char ':' pair with
      | [ f; name ] -> (int_of_string f, key_of_name name)
      | _ -> Printf.ksprintf failwith "bad --tap-key entry %s" pair)
    (String.split_on_char ',' spec)
let assert_boot = ref false
let msx_music = ref true
let sound_cart = ref ""
let pac_path = ref ""
let fmpac_rom = ref ""
let fmpac_sram = ref ""
let msx_audio = ref false
let msx_audio_bios = ref ""
let moonsound = ref false
let moonsound_rom = ref ""

let contains_sub hay needle =
  let n = String.length needle and m = String.length hay in
  n = 0
  ||
  let rec at i j = j = n || (hay.[i + j] = needle.[j] && at i (j + 1)) in
  let rec go i = i + n <= m && (at i 0 || go (i + 1)) in
  go 0

let count_nonblack rgb =
  let n = ref 0 in
  String.iteri
    (fun i c ->
      let b = Char.code c in
      if i mod 3 = 0 && (b > 8 || Char.code rgb.[i + 1] > 8 || Char.code rgb.[i + 2] > 8) then
        incr n)
    rgb;
  !n

(* --rtc-time: "host" reads the host's local clock; a fixed
   YYYY-MM-DDTHH:MM:SS keeps runs repeatable. *)
let parse_rtc_time spec =
  let host () =
    let tm = Unix.localtime (Unix.time ()) in
    Rtc.time ~year:(tm.tm_year + 1900) ~month:(tm.tm_mon + 1) ~day:tm.tm_mday
      ~hour:tm.tm_hour ~minute:tm.tm_min ~second:tm.tm_sec
  in
  let fixed () =
    match
      Scanf.sscanf_opt spec "%4d-%2d-%2dT%2d:%2d:%2d%!"
        (fun year month day hour minute second -> Rtc.time ~year ~month ~day ~hour ~minute ~second)
    with
    | Some result -> result
    | None -> Error "expected host or YYYY-MM-DDTHH:MM:SS"
  in
  match (if spec = "host" then host () else fixed ()) with
  | Ok time -> time
  | Error e -> Printf.ksprintf failwith "--rtc-time %s: %s" spec e

let read_file p =
  let ic = open_in_bin p in
  let n = in_channel_length ic in
  let s = really_input_string ic n in
  close_in ic;
  s

let () =
  Arg.parse
    [ ("--vlog", Arg.Set vlog, "  VDP 포트 쓰기 로그");
      ("--assert-boot", Arg.Set assert_boot, "  부트 완주 판정 (로고 렌더 + No cartridge), 어긋나면 exit 1");
      ("--cart", Arg.Set_string cart, "PATH  카트리지 ROM — 슬롯2 페이지1 에.");
      ("--disk", Arg.Set_string disk, "PATH  플로피 이미지(.dsk) — 드라이브 A.");
      ( "--ram-cart",
        Arg.Set ram_cart,
        "  슬롯 2 에 64KB RAM 카트 (openMSX -extb ram64k). --cart·--disk 와 같이 못 쓴다." );
      ( "--rtc-time",
        Arg.Set_string rtc_time,
        "host|YYYY-MM-DDTHH:MM:SS  RTC 시작 시각 (없으면 00-00-00 00:00:00)" );
      ("--cas", Arg.Set_string cas, "PATH  카세트 이미지(.cas) — 감아 둔 채 넣는다.");
      ( "--type",
        Arg.String (fun spec -> typed := !typed @ parse_type spec),
        "F:TEXT  프레임 F 부터 글자를 친다 (10프레임마다 한 글자, 5프레임 누름)" );
      ( "--swap-disk",
        Arg.String (fun spec -> swaps := !swaps @ [ parse_swap spec ]),
        "F:PATH  프레임 F 에 드라이브 A 의 디스크를 PATH 로 갈아 끼운다 (여러 번 가능)" );
      ( "--disk-warm",
        Arg.Set disk_warm,
        "  720프레임 워밍업 뒤 Disk ROM 2차 호출 재생 (게임 화면 경로)" );
      ( "--disk-real",
        Arg.Set disk_real,
        "  실 디스크 ROM 을 슬롯 3-3 에 (DISK_ROM env 로 경로, 기본 --roms 의 cbios_disk.rom)" );
      ( "--cart-mapper",
        Arg.String (fun s -> cart_mapper := s),
        "NAME  mapper override: " ^ String.concat "|" (List.map Msx.mapper_name rom_mappers) );
      ( "--cart-sram",
        Arg.Set_string cart_sram,
        "PATH  --cart 의 배터리 RAM 파일 (openMSX 의 .SRAM 과 같은 형식). 없으면 빈 RAM 으로 시작하고 끝날 때 쓴다" );
      ( "--rom-db",
        Arg.Set_string rom_db,
        "PATH  openMSX softwaredb.xml — 카트 매퍼를 ROM 의 SHA-1 로 찾는다 (없으면 추정)" );
      ( "--tap-key",
        Arg.String (fun spec -> tap_key_spec := spec),
        "F:KEY[,F:KEY..]  해당 프레임에 키 탭 (space/return/up/.../shift/a)" );
      ( "--tap-space",
        Arg.String
          (fun s -> tap_space := List.map int_of_string (String.split_on_char ',' s)),
        "N[,N..]  해당 프레임마다 스페이스 탭 (down 5프레임)" );
      ("--watch-mem", Arg.Set_string watch_mem, "A,B,C  RAM 쓰기 감시 (hex, 콤마 구분)");
      ("--frames", Arg.Int (fun n -> frames := n), "N  실행할 프레임");
      ("--roms", Arg.String (fun s -> rom_dir := s), "DIR  C-BIOS roms 디렉터리");
      ( "--pac",
        Arg.Set_string pac_path,
        "PATH  슬롯 1 에 PAC SRAM 카트. openMSX pac.pac 형식, 없으면 빈 SRAM 으로 시작하고 끝날 때 쓴다" );
      ( "--fmpac",
        Arg.Set_string fmpac_rom,
        "ROM  슬롯 1 에 FM-PAC. ROM 은 FM-PAC BIOS(16/32/64KB) — 저장소에 없다" );
      ( "--fmpac-sram",
        Arg.Set_string fmpac_sram,
        "PATH  FM-PAC 의 SRAM 파일 (openMSX pac 형식). 없으면 빈 SRAM 으로 시작하고 끝날 때 쓴다" );
      ( "--sound-cart",
        Arg.Set_string sound_cart,
        "scc|snatcher|sd-snatcher|expanded  슬롯 2 에 ROM 없는 사운드 카트 (빈 SCC, SCC+)" );
      ( "--msx-audio",
        Arg.Set msx_audio,
        "  ROM 없는 MSX-AUDIO(Y8950)를 포트 0xC0·0xC1 에. 슬롯을 차지하지 않는다" );
      ( "--msx-audio-bios",
        Arg.Set_string msx_audio_bios,
        "ROM  MSX-AUDIO BIOS(Panasonic FS-CA1, 128KB)를 슬롯 1 에, Y8950 과 함께. 포트는 BIOS 가 켠다" );
      ( "--moonsound",
        Arg.Set moonsound,
        "  Moonsound(YMF278B)를 꽂는다: FM 부분(OPL3)을 포트 0xC4-0xC7, 웨이브 부분을 0x7E/0x7F 에. 슬롯을 차지하지 않는다" );
      ( "--moonsound-rom",
        Arg.Set_string moonsound_rom,
        "ROM  Moonsound 를 웨이브 ROM(YRW801, 2MB)과 함께 꽂는다 (--moonsound 를 포함한다)" );
      ( "--no-msx-music",
        Arg.Clear msx_music,
        "  MSX-MUSIC 없이 (기본은 --roms 의 cbios_music.rom 을 슬롯 3-1 에)" );
      ("--out", Arg.String (fun s -> out_prefix := s), "PREFIX  덤프 접두어") ]
    (fun _ -> ())
    "boot — C-BIOS 부트";
  let env_on name = match Sys.getenv_opt name with Some v -> v <> "" | None -> false in
  Msx.set_fdc_trace (env_on "FDC_TRACE");
  Msx.set_ppi_trace (env_on "PPI_TRACE");
  let roms =
    List.map
      (fun f -> read_file (Filename.concat !rom_dir f))
      ([ "cbios_main_msx2.rom"; "cbios_logo_msx2.rom"; "cbios_sub.rom" ]
       @ if !msx_music then [ "cbios_music.rom" ] else [])
  in
  let t =
    Msx.create_with ~msx_music:!msx_music ~machine:{ ram_kb = 512; vram_kb = 128; roms }
  in
  if !rtc_time <> "" then Msx.set_rtc_time t (parse_rtc_time !rtc_time);
  if !msx_audio_bios <> "" then begin
    if !pac_path <> "" || !fmpac_rom <> "" then
      failwith "--msx-audio-bios takes slot 1: it cannot be used with --pac or --fmpac";
    if !msx_audio then failwith "--msx-audio-bios plugs its own MSX-AUDIO: drop --msx-audio";
    match Msx_audio_bios.create (Bytes.of_string (read_file !msx_audio_bios)) with
    | Error e -> Printf.ksprintf failwith "--msx-audio-bios %s: %s" !msx_audio_bios e
    | Ok bios ->
      Msx.insert_msx_audio ~bios t;
      print_endline "msx-audio=slot 1, ports 0xC0-0xC3 as the BIOS turns them on"
  end
  else if !msx_audio then begin
    Msx.insert_msx_audio t;
    print_endline "msx-audio=ports 0xC0-0xC1"
  end;
  if !moonsound || !moonsound_rom <> "" then begin
    let rom =
      if !moonsound_rom = "" then None
      else
        match Ymf278.rom_of_bytes (Bytes.of_string (read_file !moonsound_rom)) with
        | Ok rom -> Some rom
        | Error e -> Printf.ksprintf failwith "--moonsound-rom %s: %s" !moonsound_rom e
    in
    Msx.insert_moonsound ?rom t;
    Printf.printf "moonsound=FM on ports 0xC4-0xC7, wave on 0x7E/0x7F, %s\n"
      (if Option.is_some rom then "YRW801 ROM" else "no wave ROM")
  end;
  (* [begin..end] bounds the then-branch: without it the [let mapper = .. in]
     swallows every following statement (run loop, prints), so a no-cart boot
     (BIOS only or disk) ran nothing and exited silently. *)
  if !ram_cart then begin
    (* With a RAM cart, C-BIOS puts the system area (pages 2 and 3) in it;
       the disk warm-up replay moves those pages to slot 3-2 and strands
       it. *)
    if !cart <> "" || !disk <> "" then
      failwith "--ram-cart takes slot 2: it cannot be used with --cart or --disk";
    Msx.insert_ram_cartridge t
  end;
  (* A SRAM file is read before the run and written after it. A file that
     is not a PAC file, or not as long as the cart's battery RAM, stops the
     run, so its contents are never replaced. *)
  let read_sram path =
    if not (Sys.file_exists path) then Pac.blank_sram ()
    else
      match Pac.sram_of_file (read_file path) with
      | Ok s -> s
      | Error e -> Printf.ksprintf failwith "--fmpac-sram %s: %s" path e
  in
  if !pac_path <> "" && !fmpac_rom <> "" then
    failwith "--pac and --fmpac both take slot 1";
  if !fmpac_sram <> "" && !fmpac_rom = "" then failwith "--fmpac-sram needs --fmpac";
  let sram_out =
    if !pac_path <> "" then begin
      let p =
        if not (Sys.file_exists !pac_path) then Pac.create ()
        else
          match Pac.of_file (read_file !pac_path) with
          | Ok p -> p
          | Error e -> Printf.ksprintf failwith "--pac %s: %s" !pac_path e
      in
      Msx.insert_pac t p;
      Some (!pac_path, fun () -> Pac.to_file p)
    end
    else if !fmpac_rom <> "" then begin
      let sram = if !fmpac_sram = "" then None else Some (read_sram !fmpac_sram) in
      match Fmpac.create ?sram (Bytes.of_string (read_file !fmpac_rom)) with
      | Error e -> Printf.ksprintf failwith "--fmpac %s: %s" !fmpac_rom e
      | Ok f ->
        Msx.insert_fmpac t f;
        Option.map (fun _ -> (!fmpac_sram, fun () -> Pac.file_of_sram (Fmpac.sram f))) sram
    end
    else None
  in
  if !sound_cart <> "" then begin
    (* The disk interface has slot 3-3 of its own, so a disk game can have
       a sound cart. *)
    if !cart <> "" || !ram_cart then
      failwith "--sound-cart takes slot 2: it cannot be used with --cart or --ram-cart";
    let mapper : Msx.cart_mapper =
      match !sound_cart with
      | "scc" -> Scc_cart
      | "snatcher" -> Scc_plus Snatcher
      | "sd-snatcher" -> Scc_plus Sd_snatcher
      | "expanded" -> Scc_plus Expanded
      | other -> Printf.ksprintf failwith "unknown --sound-cart %s" other
    in
    Msx.load_cartridge ~mapper t "";
    Printf.printf "sound cart=%s\n" (Msx.mapper_name mapper)
  end;
  if !cart <> "" then begin
    let rom = read_file !cart in
    (* Like openMSX: an explicit mapper wins, then the software database,
       then the guess from the code. The line says which one picked it. *)
    let mapper, source =
      match !cart_mapper with
      | "" when !rom_db = "" -> (None, "guess")
      | "" -> (
        match Rom_db.parse (read_file !rom_db) with
        | Error m -> Printf.ksprintf failwith "--rom-db %s: %s" !rom_db m
        | Ok db -> (
          match Rom_db.find db rom with
          | Some (Mapper m) -> (Some m, "softwaredb")
          | Some (Not_emulated name) ->
            (None, Printf.sprintf "guess; softwaredb says %S, not emulated" name)
          | Some Untyped -> (None, "guess; softwaredb has no type for it")
          | None -> (None, "guess; not in softwaredb")))
      | name -> (
        match List.find_opt (fun m -> Msx.mapper_name m = name) rom_mappers with
        | Some m -> (Some m, "--cart-mapper")
        | None -> Printf.ksprintf failwith "unknown --cart-mapper %s" name)
    in
    Msx.load_cartridge ?mapper t rom;
    Printf.printf "cart mapper=%s (%s)\n" (Msx.mapper_name (Msx.cart_mapper t)) source
  end;
  let cart_sram_out =
    if !cart_sram = "" then None
    else begin
      if !cart = "" then failwith "--cart-sram needs --cart";
      let refuse = Printf.ksprintf failwith "--cart-sram %s: %s" !cart_sram in
      if Sys.file_exists !cart_sram then
        Result.iter_error refuse (Msx.set_cart_sram t (read_file !cart_sram));
      if Msx.cart_sram t = None then refuse "the cartridge has no battery RAM";
      Some (!cart_sram, fun () -> Option.get (Msx.cart_sram t))
    end
  in
  (if !cas <> "" then
     match Msx.insert_cassette t (read_file !cas) with
     | Ok () -> ()
     | Error e -> Printf.ksprintf failwith "--cas %s: %s" !cas e);
  if !disk <> "" then begin
    let disk_rom =
      if not !disk_real then None
      else begin
        let path =
          match Sys.getenv_opt "DISK_ROM" with
          | Some path -> path
          | None -> Filename.concat !rom_dir "cbios_disk.rom"
        in
        match Msx.disk_rom_of_string (read_file path) with
        | Ok rom -> Some rom
        | Error e -> Printf.ksprintf failwith "--disk-real %s: %s" path e
      end
    in
    Msx.load_disk ~interface_rom:(not !disk_warm) ?disk_rom t (read_file !disk);
    if !tap_key_spec <> "" then tap_keys := parse_tap_keys !tap_key_spec;
  Msx.set_disk_call_log true
  end;
  Msx.set_ldirvm_log true;
  Msx.set_pc_hist true;
  if !watch_mem <> "" then
    Msx.set_watch_mem
      (List.map (fun s -> int_of_string ("0x" ^ s)) (String.split_on_char ',' !watch_mem));
  (try
     (* WATCH_ENTER_AT 이 있으면 프레임 루프 안에서 그 프레임에 건다 —
        0x0000 같은 부트 주소를 처음이 아니라 재진입에서 잡으려면. *)
     ignore (Sys.getenv "WATCH_ENTER_AT");
     ()
   with Not_found ->
   try
     let env = Sys.getenv "WATCH_ENTER" in
     let c = String.index env ',' in
     Msx.set_watch_enter
       (int_of_string ("0x" ^ String.sub env 0 c))
       (int_of_string ("0x" ^ String.sub env (c + 1) (String.length env - c - 1)))
   with Not_found -> Msx.set_watch_enter 0x8000 0xc000);
(try
   let v = Sys.getenv "TRACE_FROM" in
   let c = String.index v (char_of_int 58) in let n = int_of_string (String.sub v (c + 1) (String.length v - c - 1)) in
   Msx.set_trace_from (int_of_string ("0x" ^ String.sub v 0 4)) n
 with Not_found -> ());
  let () = ignore (Msx.ldirvm_log_calls ()) in
  (* The SRAM files are written when the run ends, registered only now that
     every argument was taken: a refused run leaves them alone. at_exit,
     because --assert-boot ends the run with [exit] before the dumps. The
     bytes go to a temporary file renamed over the old one, so a run cut
     short while writing keeps the previous save. *)
  let save_at_exit (path, contents) =
    at_exit (fun () ->
        let tmp = path ^ ".tmp" in
        let oc = open_out_bin tmp in
        output_string oc (contents ());
        close_out oc;
        Sys.rename tmp path;
        Printf.printf "wrote %s\n" path)
  in
  Option.iter save_at_exit sram_out;
  Option.iter save_at_exit cart_sram_out;
  (* 마지막 30개 고유 PC 구간을 남긴다 — 루프 구조 확인용. *)
  let ring = Array.make 64 0 in
  let ridx = ref 0 in
  let rec run_frame n =
    if n = 0 then ()
    else begin
      Msx.step t ~frames:1;
      (try
         let env = Sys.getenv "WATCH_ENTER_AT" in
         if !ridx = int_of_string env then begin
           let e = Sys.getenv "WATCH_ENTER" in
           let c = String.index e ',' in
           Msx.set_watch_enter
             (int_of_string ("0x" ^ String.sub e 0 c))
             (int_of_string ("0x" ^ String.sub e (c + 1) (String.length e - c - 1)))
         end
       with Not_found -> ());
      if List.mem !ridx !tap_space then assert (Msx.set_key t Space ~pressed:true);
      if List.exists (fun f -> f + 5 = !ridx) !tap_space then
        assert (Msx.set_key t Space ~pressed:false);
      List.iter
        (fun (f, k) ->
          if !ridx = f then ignore (Msx.set_key t k ~pressed:true);
          if !ridx = f + 5 then ignore (Msx.set_key t k ~pressed:false))
        !tap_keys;
      List.iter
        (fun (f, path) ->
          if !ridx = f then
            match Msx.change_disk t (In_channel.with_open_bin path In_channel.input_all) with
            | Ok () -> ()
            | Error e -> Printf.ksprintf failwith "--swap-disk %s: %s" path e)
        !swaps;
      List.iter
        (fun (f, k, down) ->
          if !ridx = f && not (Msx.set_key t k ~pressed:down) then
            failwith "--type: a character has no key on the international layout")
        !typed;
      ring.(!ridx land 63) <- Msx.dump_pc t;
      incr ridx;
      let dlo, dhi =
        try
          let env = Sys.getenv "DENSE" in
          let c = String.index env ',' in
          (int_of_string (String.sub env 0 c),
           int_of_string (String.sub env (c + 1) (String.length env - c - 1)))
        with Not_found -> (500, 525)
      in
      if !ridx mod 30 = 0 || (!ridx >= dlo && !ridx <= dhi) then begin
        let rgb = Msx.frame_rgb t in
        let nb = count_nonblack rgb in
        Printf.eprintf
          "f=%d pc=%04x s0=%02x irq=%b halt=%b R1=%02x nb=%d ppi=%02x sl3=%02x iff1=%b\n%!"
          !ridx (Msx.dump_pc t) (Msx.vdp_status0 t) (Msx.vdp_irq_active t)
          (Msx.cpu_halted t) (Msx.vdp_regs t).(1) nb (Msx.ppi_a t)
          (Msx.slot3_sel t) (Msx.cpu_iff1 t);
        let ln, cy = Msx.vdp_line t in
        Printf.eprintf "  ln=%d cy=%d R15=%02x\n%!" ln cy (Msx.vdp_regs t).(15)
      end;
      run_frame (n - 1)
    end
  in
  (* 부트 완주 자동 판정: 로고(SCREEN5 비트맵) → 페이드 → "No cartridge".
     로고는 텍스트가 아니라 픽셀 수로, 최종 화면은 screen_text 로 잡는다. *)
  if !assert_boot then begin
    run_frame 30;
    let nb_logo = count_nonblack (Msx.frame_rgb t) in
    if nb_logo < 10_000 then begin
      Printf.eprintf "assert boot FAIL: logo not rendered (f=30 nonblack=%d)\n%!" nb_logo;
      exit 1
    end;
    run_frame 570;
    let txt = Msx.screen_text t in
    if not (contains_sub txt "No cartridge") then begin
      Printf.eprintf "assert boot FAIL: no \"No cartridge\" at f=600\n%s\n%!" txt;
      exit 1
    end;
    let nb_final = count_nonblack (Msx.frame_rgb t) in
    if nb_final < 49_000 then begin
      Printf.eprintf "assert boot FAIL: final screen dark (nonblack=%d)\n%!" nb_final;
      exit 1
    end;
    Printf.printf "assert boot ok: logo=%d final=%d\n" nb_logo nb_final;
    exit 0
  end;
  (* --disk-warm: C-BIOS 를 720 프레임 정주행시켜 F380 인터슬롯 프리미티브를
     RAM 에 심은 뒤 Disk ROM 의 2차 호출(0xC01E CY=1)을 재생한다 — 카트
     INIT 경로가 KOEI.SYS 진입 후 재부트하는 동안 (실측 f≈330), 게임 화면
     까지 가는 쪽이다. *)
  (if !disk_warm && !disk <> "" then begin
     (* WARM: 워밍업 프레임을 --frames 에서 분리 — 재생 후 길이를 고정한 채
        워밍업 길이만 바꾸는 차분 실험용. *)
     let warm =
       try int_of_string (Sys.getenv "WARM") with Not_found -> min !frames 720 in
     run_frame warm;
     (* PRE_DUMP: 재생 직전 상태 — Z80 이 보는 64K 전체와 ppi/slot/VDP 헤더. *)
     (try
        let path = Sys.getenv "PRE_DUMP" in
        let oc = open_out_bin path in
        Printf.fprintf oc "# pc=%04x ppi=%02x sl3=%02x mode=%s regs="
          (Msx.dump_pc t) (Msx.ppi_a t) (Msx.slot3_sel t)
          (Msx.display_mode_to_string (Msx.display_mode t));
        Array.iteri
          (fun i v -> Printf.fprintf oc "%s%02x" (if i = 0 then "" else ",") v)
          (Msx.vdp_regs t);
        Printf.fprintf oc "\n";
        for row = 0 to 4095 do
          Printf.fprintf oc "%04x" (row * 16);
          for j = 0 to 15 do
            Printf.fprintf oc " %02x" (Msx.mem_read t ((row * 16) + j))
          done;
          Printf.fprintf oc "\n"
        done;
        close_out oc
      with Not_found -> ());
     match Msx.boot_disk t with
     | Ok () -> ()
     | Error m -> Printf.ksprintf failwith "disk boot: %s" m
   end);
  run_frame !frames;
  Printf.printf "last pcs:";
  for i = !ridx - 16 to !ridx - 1 do
    Printf.printf " %04x" ring.(i land 63)
  done;
  print_newline ();
  let rgb = Msx.frame_rgb t in
  (* 통계 *)
  let nonblack = ref 0 in
  String.iteri
    (fun i c ->
      let b = Char.code c in
      if i mod 3 = 0 && (b > 8 || Char.code rgb.[i + 1] > 8 || Char.code rgb.[i + 2] > 8) then
        incr nonblack)
    rgb;
  Printf.printf "frames=%d pc=%04x nonblack=%d mode=%s\n%!" !frames (Msx.dump_pc t) !nonblack
    (Msx.display_mode_to_string (Msx.display_mode t));
  if !disk <> "" then begin
    let calls = Msx.disk_call_entries () in
    Printf.printf "disk calls=%d\n" (List.length calls);
    let n_calls = List.length calls in
    List.iteri
      (fun i (pc, a, bc, de, hl, f) ->
        (* 처음 20 개는 부트 관행, 마지막 20 개는 도달한 국면의 관행 *)
        if i < 20 || i >= n_calls - 20 then
          Printf.printf "  disk @%04x a=%02x bc=%04x de(sec)=%04x hl(addr)=%04x f=%02x\n"
            pc a bc de hl f)
      calls;
    Array.iteri
      (fun i n -> if n > 0 then Printf.printf "bdos %02x: %d\n" i n)
      (Msx.bdos_counts ());
    (* 메모리 매핑 FDC 창(0x7FF8+) 교환의 마지막 32개 — 실ROM 드라이버와
       칩 모델의 상호작용 진단용. kind: 1=쓰기 0=읽기. *)
    let fdcs = Msx.fdc_recent_calls () in
    Printf.printf "fdc ops=%d\n" (Array.length fdcs);
    let writes = ref [] and reads = ref [] in
    Array.iter
      (fun (kind, port, v, pc) ->
        if kind = 1 then writes := (port, v, pc) :: !writes
        else reads := (port, v, pc) :: !reads)
      fdcs;
    List.iteri
      (fun i (port, v, pc) ->
        if i < 40 then Printf.printf "  fdc W %04x=%02x @%04x\n" port v pc)
      (List.rev !writes);
    Printf.printf "fdc reads=%d (W=%d)\n" (List.length !reads) (List.length !writes);
    List.iteri
      (fun i (port, v, pc) ->
        if i < 16 || i >= List.length !reads - 16 then
          Printf.printf "  fdc R %04x=%02x @%04x\n" port v pc)
      !reads
  end;
  Msx.debug_dump t;
  (* SCREEN7 판정 보조: 64K 페이지별로 256바이트 줄(한 표시 줄)의 non-zero
     바이트 수. 한 줄 걸러 비면 인터레이스, 반대 페이지에 있으면 베이스
     오산정, 골고루 차 있으면 렌더 버그. *)
  (try
     ignore (Sys.getenv "ROWSTAT");
     for p = 0 to 1 do
       let base = p * 0x10000 in
       Printf.eprintf "rows page%d:\n%!" p;
       for y = 0 to 211 do
         let c = ref 0 in
         for x = 0 to 255 do
           if Msx.vram_read t (base + (y * 256) + x) <> 0 then incr c
         done;
         Printf.eprintf "%d " !c;
         if y mod 32 = 31 then Printf.eprintf "\n%!"
       done;
       Printf.eprintf "\n%!"
     done
   with Not_found -> ());
  (* SCREEN7 진단: 페이지마다 렌더러와 같은 패킹(2px/바이트, 256B/줄)으로
     전폭 512×212 덤프 — R#2 가 고른 페이지와 그림이 실제로 있는 페이지가
     갈리는지, 다운샘플이 무늬를 부수는지 본다 (삼국지2 moire 실측). *)
  (try
     let n = int_of_string (Sys.getenv "G6_PAGES") in
     let pal = Msx.palette_entries t in
     for p = 0 to n - 1 do
       let base = p * 0x10000 in
       let img = Bytes.make (512 * 212 * 3) '\000' in
       for y = 0 to 211 do
         for x = 0 to 511 do
           let b = Msx.vram_read t (base + (y * 256) + (x lsr 1)) in
           let nib = if x land 1 = 0 then b lsr 4 else b land 15 in
           let r, g, bl = pal.(nib) in
           let i = (y * 512 + x) * 3 in
           Bytes.set img i (Char.chr r);
           Bytes.set img (i + 1) (Char.chr g);
           Bytes.set img (i + 2) (Char.chr bl)
         done
       done;
       let oc = open_out_bin (Printf.sprintf "%s.g6p%d.ppm" !out_prefix p) in
       Printf.fprintf oc "P6\n512 212\n255\n%s" (Bytes.to_string img);
       close_out oc
     done
   with Not_found -> ());
  let (active, n, ny, anx, dy) = Msx.tx_state t in
  Printf.printf "tx active=%b count=%d ny=%d anx=%d dy=%d\n" active n ny anx dy;
  List.iter
    (fun (c, dx, dy, ny) -> Printf.printf "cmd cmr=%02x dx=%d dy=%d ny=%d\n" c dx dy ny)
    (Msx.cmd_history t);
  List.iter
    (fun (hl, de, bc) -> Printf.printf "ldirvm hl=%04x de=%04x bc=%04x\n" hl de bc)
    (Msx.ldirvm_log_calls ());
  List.iter
    (fun (n, a, v, pc) ->
      Printf.printf "watch #%d %04x=%02x @%04x\n" n a v pc)
    (Msx.watch_mem_entries ());
  let hist = Msx.pc_histogram () in
  Printf.printf "pc hist:";
  Array.iteri (fun i n -> if n > 1000 then Printf.printf " %02x:%d" i n) hist;
  print_newline ();
  (try
     let env = Sys.getenv "VRAM_DUMP" in
     let i = String.index env ',' in
     Msx.vram_hex t (int_of_string ("0x" ^ String.sub env 0 i))
       (int_of_string ("0x" ^ String.sub env (i + 1) (String.length env - i - 1)))
   with Not_found -> ());
  (try
     let env = Sys.getenv "RAM_DUMP" in
     let i = String.index env ',' in
     Msx.ram_hex t (int_of_string ("0x" ^ String.sub env 0 i))
       (int_of_string ("0x" ^ String.sub env (i + 1) (String.length env - i - 1)))
   with Not_found -> ());
  (* MEM_DUMP: RAM_DUMP 가 매퍼 세그먼트 0 기준이라 페이지3(부트섹터·KOEI
     코드)을 못 본다 — Z80 이 보는 주소 그대로 (mem_read) 덤프. *)
  (try
     let env = Sys.getenv "MEM_DUMP" in
     let i = String.index env ',' in
     let a0 = int_of_string ("0x" ^ String.sub env 0 i) in
     let n = int_of_string ("0x" ^ String.sub env (i + 1) (String.length env - i - 1)) in
     for row = 0 to (n - 1) / 16 do
       Printf.eprintf "mem %04x:" (a0 + (row * 16));
       for j = 0 to 15 do
         Printf.eprintf " %02x"
           (Msx.mem_read t ((a0 + (row * 16) + j) land 0xffff))
       done;
       Printf.eprintf "\n%!"
     done
   with Not_found -> ());
  print_string (Msx.screen_text t);
  (if !vlog then
     List.iter
       (fun (p, a, v) -> Printf.printf "w %02x a=%05x v=%02x\n" p a v)
       (List.filter (fun (p, _, _) -> p = 0x99 || p = 0x98 || p = 0x9B)
          (Msx.vdp_write_log t)));
  let oc = open_out_bin (!out_prefix ^ ".ppm") in
  let frame_w, frame_h = Msx.frame_dims t in
  Printf.fprintf oc "P6\n%d %d\n255\n%s" frame_w frame_h rgb;
  close_out oc;
  Printf.printf "wrote %s.ppm\n" !out_prefix
