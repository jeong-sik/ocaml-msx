# ocaml-msx

MSX2+ 에뮬레이터 코어. OCaml. 순수 라이브러리(시간·입출력 없음)로, 클라이언트가
붙는다: `bin/msx_demo`(터미널 데모), masc TUI 스펙테이터 탭, keeper 도구.

상태: 스텁. Z80/V9938 은 아직 없고 프레임은 테스트 패턴이다. 함수 모양은 최종본과
같아서 클라이언트는 지금부터 이 인터페이스를 대상으로 붙는다. 계획은 [ROADMAP.md](ROADMAP.md).

```sh
dune build
dune exec bin/msx_demo.exe              # Ctrl-C 로 종료
dune exec bin/msx_demo.exe -- --frames 3  # 3프레임만 찍고 종료 (CI/확인용)
```

라이선스: MIT. 기계 BIOS 는 C-BIOS(2-clause BSD)만 실는다. 게임 덤프는 사용자 소관.

소리는 요청할 때만 만든다. `Msx.start_audio t ~rate` 를 부르면 그 T-state 부터
PSG, 키 클릭(PPI 포트 C bit 7), MSX-MUSIC 의 YM2413(포트 0x7C·0x7D)을 섞어 PCM 을 만든다.
MSX-MUSIC ROM 은 `machine.roms` 의 네 번째(`cbios_music.rom`)로 주면 슬롯 3-1 에 보인다.
MSX-MUSIC 이 없는 기계는 `Msx.create_with ~msx_music:false` 로 만든다.
MegaROM 매퍼는 ROM 코드를 보고 추정한다. 추정은 Konami, Konami SCC, ASCII8, ASCII16 만 고른다.
다른 매퍼는 `boot.exe --rom-db PATH`(openMSX 의 softwaredb.xml)나 `--cart-mapper NAME` 으로 고른다. 이름은 `boot.exe --help` 에 있다.
슬롯 2 카트리지의 Konami SCC 도 섞는다. Konami SCC MegaROM(`Konami_scc`)은 0x9000 에 0x3F 를 쓰면 0x9800 에 SCC 가 열린다.
ROM 없는 사운드 카트는 `Msx.load_cartridge ~mapper:Scc_cart t ""`(빈 SCC 카트)와 `~mapper:(Scc_plus Snatcher)`(SCC+, `Sd_snatcher`·`Expanded` 도 있다)로 꽂는다.
`boot.exe --sound-cart scc|snatcher|sd-snatcher|expanded` 가 같은 일을 한다.
디스크 인터페이스는 NMS 8250 처럼 슬롯 3-3 에 따로 있다. 그래서 디스크 게임(`--disk`)과 슬롯 2 의 사운드 카트를 같이 꽂는다.
`boot.exe --disk` 는 C-BIOS 를 720프레임 돌린 뒤 부트 섹터로 들어간다. `--frames` 는 그 뒤부터 센다. 실 디스크 ROM(`--disk-real`)은 스스로 부팅한다.
슬롯 배치: 0 = main ROM, 1 = PAC·FM-PAC, 2 = 게임 카트나 사운드 카트, 3-0 = sub ROM, 3-1 = MSX-MUSIC, 3-2 = RAM, 3-3 = 디스크 인터페이스.
슬롯 1 에는 PAC SRAM 카트(`Msx.insert_pac`, `boot.exe --pac PATH`)나 FM-PAC(`Msx.insert_fmpac`, `boot.exe --fmpac ROM --fmpac-sram PATH`)을 꽂는다.
FM-PAC BIOS 는 저작권이 있어 저장소에 없다. 호출자가 ROM 파일을 준다.
SRAM 파일은 openMSX 의 `pac.pac` 형식(`PAC2 BACKUP DATA` + 8190바이트)이고, 실행이 끝나면 쓴다.
MSX-AUDIO(Y8950)는 `Msx.insert_msx_audio`, `boot.exe --msx-audio` 로 꽂는다. 포트 0xC0·0xC1 로 닿는다.
FM 9채널과 리듬, 타이머 둘, 상태 플래그, IRQ 가 돈다.
ADPCM 은 샘플 메모리 256KB 를 쓰고, 메모리의 샘플과 CPU 가 0Fh 로 보내는 바이트를 둘 다 튼다.
8비트 DAC(포트 0x0A)는 없고, 13비트 DAC(R#15-17)는 값만 받고 소리를 내지 않는다.
MSX-AUDIO BIOS 는 저작권이 있어 저장소에 없다. BIOS 없이도 기계는 돈다. 이때 확장 BIOS 로 MSX-AUDIO 를 찾는 소프트웨어는 못 찾는다.
BIOS ROM(Panasonic FS-CA1, 128KB)을 주면 `Msx.insert_msx_audio ~bios`, `boot.exe --msx-audio-bios ROM` 로 슬롯 1 에 꽂는다.
슬롯 1 을 쓰므로 PAC·FM-PAC 과 같이 못 꽂는다. 32KB 뱅크 넷(0x7FFE), 뱅크 0 의 RAM 4KB, 포트 켜기(0x7FFF)가 있다.
이 카트에서는 0xC0·0xC1 과 0xC2·0xC3 이 BIOS 가 0x7FFF 로 켠 뒤에만 Y8950 에 닿는다. I/O 핀 3 이 낮으면 소리가 난다.
Moonsound(YMF278B)는 `Msx.insert_moonsound`, `boot.exe --moonsound` 로 꽂는다. FM 부분(OPL3)은 포트 0xC4-0xC7, 웨이브 부분은 0x7E·0x7F 다.
FM 부분은 18채널, 4오퍼레이터 연결, 파형 8개, 출력 A·B, 타이머 둘(33.8688 MHz 클럭 기준), 상태의 busy·NEW2 비트, IRQ 가 돈다.
OPL3 합성은 ocaml-dos 의 것을 옮겼고, ymfm 의 YMF262 샘플과 견준다.
웨이브 부분은 슬롯 24개가 8·12·16비트 샘플을 44100 Hz 로 튼다. 샘플 RAM 은 640KB 다.
YRW801 웨이브 ROM(2MB)은 운영자가 `Msx.insert_moonsound ~rom`, `boot.exe --moonsound-rom ROM` 으로 준다. 없으면 그 2MB 는 FFh 로 읽힌다.
`Msx.take_audio` 는 지난번 뒤로 끝난 샘플을 16비트 모노로 돌려준다.
`Msx.wav_header` 는 그 샘플 앞에 붙일 WAV 헤더다.
소리를 켜든 끄든 기계가 가는 길과 세이브 스테이트 바이트는 같다.
소리를 끄면 아무것도 합성하지 않는다.
늦게 켰을 때와 복원 뒤에 달라지는 점은 `lib/msx.mli` 의 Sound 절에 적었다.

Use `replay --restore-state checkpoint.state --change-disk next.dsk --ledger input.jsonl --trace-disk` to diagnose the exact BIOS/BDOS calls after a media change. The trace includes extended disk BIOS entries and is opt-in.

Replay ledgers contain one JSON object per line with a nonnegative integer `frame`, a nonempty string `key`, and `edge` equal to `down` or `up`; caller metadata such as `who` is retained in the source ledger but does not affect input. JSON whitespace and escapes are accepted, blank lines are ignored, and malformed rows or duplicate fields fail with a line number instead of being skipped. Same-frame edges retain their recorded order. An empty ledger deliberately replays no input.

Disk games can create root-directory files through MSX-DOS FCB call 16h and write blocks through 26h. Writes update FAT12 image bytes, including mirrored allocation tables; checkpoints retain them. Nonzero-extent create preserves an existing file, and zero-count block writes resize it. Invalid geometry, inconsistent allocation or insufficient space reject before replacing image bytes. A valid formatted disk is required.
