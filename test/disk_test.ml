(* FAT12 + BDOS 디스크 부트 경로 증명. 부트섹터(BPB + 부트코드 + FCB), FAT,
   루트 엔트리, MSXDOS.SYS 페이로드를 전부 이 파일 안에서 직접 만든다 — 외부
   이미지 무의존. C-BIOS ROM(roms/, gitignore)이 없으면 SKIP.

   증명하는 사슬: INIT 트랩 → 부트섹터 0xC000 로드/실행 → BDOS Open(0x0F) 이
   FAT12 루트에서 MSXDOS.SYS 를 찾음 → Set DMA(0x1A) → Random block read(0x27)
   가 0x0100 으로 복사 → JP 0x0100 → 페이로드가 VDP 포트로 VRAM 0x1800 에
   "FAT12 OK" 를 쓴다. 실기 MSX-DOS 부트와 같은 호출 순서다. *)

let failures = ref 0

let check name cond =
  if not cond then begin
    incr failures;
    Printf.eprintf "FAIL %s\n%!" name
  end

let read_file p =
  let ic = open_in_bin p in
  let n = in_channel_length ic in
  let s = really_input_string ic n in
  close_in ic;
  s

let sbytes a = String.init (Array.length a) (fun i -> Char.chr a.(i))

let u16 b off v =
  Bytes.set b off (Char.chr (v land 0xff));
  Bytes.set b (off + 1) (Char.chr ((v lsr 8) land 0xff))

(* 부트코드 (+0x1E). RET NC 로 INIT 의 carry 를 검사한 뒤, 실기 부트 절차와
   같은 BDOS 호출 열을 수행하고 커널(0x0100)로 점프한다. *)
let boot_code =
  sbytes
    [| 0xD0; (* RET NC — carry set 으로 진입하면 통과 *)
       0x31; 0x1F; 0xF5; (* LD SP,0xF51F *)
       0x11; 0xB0; 0xC0; (* LD DE,0xC0B0 (FCB) *)
       0x0E; 0x0F; (* LD C,open *)
       0xCD; 0x7D; 0xF3; (* CALL 0xF37D *)
       0x3C; (* INC A *)
       0xCA; 0x00; 0x00; (* JP Z,0x0000 — open 실패면 재부트로 *)
       0x11; 0x00; 0x01; (* LD DE,0x0100 (DMA) *)
       0x0E; 0x1A; (* LD C,set dma *)
       0xCD; 0x7D; 0xF3;
       0x21; 0x01; 0x00; (* LD HL,1 (레코드 수) *)
       0x11; 0xB0; 0xC0; (* LD DE,FCB *)
       0x0E; 0x27; (* LD C,read block *)
       0xCD; 0x7D; 0xF3;
       0xC3; 0x00; 0x01 (* JP 0x0100 *) |]

(* 페이로드 = 가짜 MSXDOS.SYS. page0 이 RAM 이 된 뒤라 BIOS 직접 call 은
   무효 — VDP 포트(0x99 주소, 0x98 데이터)로 name table 0x1800 에 직접 쓴다.
   [payload_code] 뒤에 8자 마커가 붙는다 — 디스크 교체 테스트가 같은 파일
   이름에 다른 마커를 심어 "읽은 내용"을 구별한다. *)
let payload_code =
  sbytes
    [| 0x3E; 0x00; (* LD A,0x00 — 주소 하위 *)
       0xD3; 0x99;
       0x3E; 0x58; (* LD A,0x58 — 0x1800>>8 | write *)
       0xD3; 0x99;
       0x21; 0x15; 0x01; (* LD HL,0x0115 (msg) *)
       0x06; 0x08; (* LD B,8 *)
       0x7E; (* LD A,(HL) *)
       0xD3; 0x98; (* OUT (0x98),A *)
       0x23; (* INC HL *)
       0x10; 0xFA; (* DJNZ *)
       0x18; 0xFE (* JR $ *) |]
;;

(* 720KB 2DD 지오메트리 FAT12 디스크 한 장 — [msg] 는 페이로드 마커. *)
let dsk_with_marker msg =
  let d = Bytes.make (1440 * 512) '\000' in
  Bytes.set d 0 '\xEB'; (* jmp $ — 부트 가능 마커 *)
  Bytes.set d 1 '\xFE';
  Bytes.set d 2 '\x90';
  Bytes.blit_string "MSXHARNS" 0 d 3 8;
  u16 d 0x0B 512; (* bytes/sector *)
  Bytes.set d 0x0D '\x02'; (* sectors/cluster *)
  u16 d 0x0E 1; (* reserved *)
  Bytes.set d 0x10 '\x02'; (* FAT 개수 *)
  u16 d 0x11 112; (* 루트 엔트리 *)
  u16 d 0x13 1440; (* 총 섹터 *)
  Bytes.set d 0x15 '\xF9'; (* media *)
  u16 d 0x16 3; (* sectors/FAT *)
  u16 d 0x18 9; (* sectors/track *)
  u16 d 0x1A 2; (* heads *)
  Bytes.blit_string boot_code 0 d 0x1E (String.length boot_code);
  (* FCB @ 0xC0B0: 드라이브 0 + "MSXDOS  SYS". 레코드 크기(0x0E)=0 → 128 기본. *)
  Bytes.blit_string "\x00MSXDOS  SYS" 0 d 0xB0 12;
  (* FAT 1/2: media 예약 + 클러스터 2 = EOI. *)
  for f = 0 to 1 do
    let base = (1 + (f * 3)) * 512 in
    Bytes.set d base '\xF9';
    Bytes.set d (base + 1) '\xFF';
    Bytes.set d (base + 2) '\xFF';
    Bytes.set d (base + 3) '\xFF';
    Bytes.set d (base + 4) '\x0F'
  done;
  (* 루트 엔트리 0 @ 섹터 7: MSXDOS.SYS, 클러스터 2, 128 바이트. *)
  let r = 7 * 512 in
  Bytes.blit_string "MSXDOS  SYS" 0 d r 11;
  Bytes.set d (r + 11) '\x20';
  u16 d (r + 26) 2;
  u16 d (r + 28) 128;
  (* 데이터 클러스터 2 @ 섹터 14 — 코드 + 마커. *)
  let pl = payload_code ^ msg in
  Bytes.blit_string pl 0 d (14 * 512) (String.length pl);
  Bytes.to_string d

let dsk () = dsk_with_marker "FAT12 OK"

let rom_names =
  [ "cbios_main_msx2.rom"; "cbios_logo_msx2.rom"; "cbios_sub.rom" ]

(* dune 실행 CWD가 어디냐에 따라 roms/ 가 다른 상대 깊이에 있다. *)
let roms_dir () =
  List.find_opt
    (fun dir -> List.for_all (fun f -> Sys.file_exists (Filename.concat dir f)) rom_names)
    [ "roms/cbios"; "../roms/cbios"; "../../roms/cbios"; "../../../roms/cbios" ]

let () =
  match roms_dir () with
  | None -> Printf.eprintf "SKIP disk_test: C-BIOS ROM 없음 (roms/ 는 gitignore)\n%!"
  | Some dir ->
    let roms = List.map (fun f -> read_file (Filename.concat dir f)) rom_names in
    (* 워밍업 재생 경로의 ROM 노출 계약 (삼국지2 부트 회귀, 09-09):
       load_disk ~interface_rom:false 는 인터페이스 ROM 을 장착하지 않는다 —
       C-BIOS 가 이를 발견하면 섹터 부트를 재진입해 게임 로더가 워밍업 중에
       새어 나갔다(실측: 720 프레임 워밍업의 f~240 부터 KOEI 로더 폴링, 재생
       후 e1dc 스톨). 순수 워밍업은 부트 섹터를 읽지 않는다. *)
    let warm = Msx.create ~machine:{ ram_kb = 512; vram_kb = 128; roms } in
    Msx.set_disk_call_log true;
    let before = List.length (Msx.disk_call_entries ()) in
    Msx.load_disk ~interface_rom:false warm (dsk ());
    Msx.step warm ~frames:720;
    let leaked = List.length (Msx.disk_call_entries ()) - before in
    check (Printf.sprintf "warm-up alone reads no boot sector (%d disk traps)" leaked)
      (leaked = 0);
    (* boot_disk 는 재생 시점에 인터페이스 ROM 을 장착한다 — ppi_a=0xfb 의
       page1(slot2) 0x4000 에서 "AB" 가 보여야 로더의 0x4013 호출이 산다. *)
    (match Msx.boot_disk warm with
     | Error m ->
       incr failures;
       Printf.eprintf "FAIL boot_disk after a clean warm-up: %s\n%!" m
     | Ok () ->
       check "boot_disk mounts the interface ROM (AB at 0x4000)"
         (Msx.mem_read warm 0x4000 = Char.code 'A'
         && Msx.mem_read warm 0x4001 = Char.code 'B'));
    let t = Msx.create ~machine:{ ram_kb = 512; vram_kb = 128; roms } in
    Msx.set_disk_call_log true;
    Msx.load_disk ~interface_rom:true t (dsk ());
    for _ = 1 to 500 do Msx.step t ~frames:1 done;
    let entries = Msx.disk_call_entries () in
    check "boot sector loader ran INIT + open/setdma/read"
      (List.length entries >= 4
      && List.exists (fun (pc, _, _, _, _, _) -> pc = 0xf37d) entries);
    Printf.eprintf "disk_test: %d disk traps\n%!" (List.length entries);
    let got = String.init 8 (fun i -> Char.chr (Msx.vram_read t (0x1800 + i))) in
    check (Printf.sprintf "disk boot renders payload at 0x1800 (got %S)" got)
      (got = "FAT12 OK");
    (* change_disk: 머신을 재부팅하지 않고 디스크만 갈아끼운다 — 같은 파일
       이름(MSXDOS.SYS)에 다른 마커를 심은 두 번째 디스크로 2차 호출을
       재실행하면 로더가 새 이미지를 읽는다. no-disk 머신의 거부도 함께. *)
    (match Msx.change_disk t (dsk_with_marker "DISK2 OK") with
     | Error m ->
       incr failures;
       Printf.eprintf "FAIL change_disk on a loaded machine succeeds: %s\n%!" m
     | Ok () -> (
       match Msx.boot_disk t with
       | Error m ->
         incr failures;
         Printf.eprintf "FAIL boot_disk replays onto the swapped disk: %s\n%!" m
       | Ok () ->
         Msx.step t ~frames:400;
         let got2 = String.init 8 (fun i -> Char.chr (Msx.vram_read t (0x1800 + i))) in
         check (Printf.sprintf "the swapped disk renders its own marker (got %S)" got2)
           (got2 = "DISK2 OK")));
    let bare = Msx.create ~machine:{ ram_kb = 64; vram_kb = 128; roms = [ ""; ""; "" ] } in
    (match Msx.change_disk bare "x" with
     | Ok () -> check "change_disk without a disk loaded is refused" false
     | Error _ -> ());
    if !failures > 0 then exit 1
