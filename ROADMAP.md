# ocaml-msx 로드맵

MSX2+ 를 OCaml 로 에뮬레이트한다. 최종 목표는 두 개다:

1. 사람이 masc TUI 탭 하나로 게임을 플레이한다.
2. 같은 기계에 Keeper 가 도구로 입력을 넣어 같이 플레이한다.

## 목표 게임 (완료 판정의 기준)

| 게임 | 미디어 | 요구 |
|---|---|---|
| 몽환전사 바리스 | ROM (재믹스 유통) | MSX2, V9938, command engine, 라인 인터럽트 |
| 몽환전사 바리스 2 | 디스크 | + FDC(.DSK) |
| 이스 II | 디스크 2장 | + FM-PAC(YM2413), PAC SRAM 세이브 |
| 룬 마스터 II | 디스크, MSX2, 턴제 보드 RPG | Keeper 동시 플레이 타깃 (P5) |

게임 덤프는 사용자 소관. 이 저장소는 C-BIOS(2-clause BSD)만 실어 배포한다.

## 사다리

| 단계 | 내용 | 완료 기준 |
|---|---|---|
| P0 | Z80 코어 + zexall/zexdoc 하네스 | **완료 (2026-09-07)** — zexall·zexdoc 전 그룹 PASS, 5.76B 명령 / 46.7G T-state. 하네스: `bin/zex.exe`, 단위 벡터 `bin/vectors.exe`, C 오라클 차등 `bin/trace.exe` + `test/zex/diff_driver.c` |
| P1 | MSX1 — V9938 의 TMS 호환 모드, PPI, RAM, C-BIOS | **완료 (2026-09-07)** — XSpelunker(32KB 카트리지, SCREEN 2 + 스프라이트 모드 1) 가 부트 로고 → 타이틀 → LEVEL 1-1 → 게임플레이. 하네스 `bin/boot.exe --roms roms/cbios --cart <rom> --tap-space 340,420`. 남은 틈: 색 0 투명 → R#7 배경색, 스프라이트 라인 제한·충돌 플래그, 멀티컬러(SCREEN 3). 조이스틱 방향은 방향키가 커서(행 8)와 joy1 비트(PSG R#14)를 함께 구동해 닫힘 |
| P2 | MSX2 — command engine, 라인 인터럽트, 128KB VRAM, 팔레트 | 바리스 1·2 (사람이 TUI 로) |
| P3 | 디스크·사운드 — FDC(.DSK), PSG, YM2413, PAC | 이스 II (FM 음악, 세이브). 소리(2026-12-11): PSG 를 합성하고, 포트 0x7C·0x7D 의 YM2413 을 출력에 이었다. `start_audio`·`take_audio` 로 PCM 을 가져간다. MSX-MUSIC ROM(`APRLOPLL`)은 openMSX C-BIOS_MSX2+ 처럼 슬롯 3-1 page 1 에 꽂는다. ROM 을 넘기는 곳은 boot.exe 뿐이다. replay.exe 와 masc 는 아직 ROM 셋만 넘겨, 그쪽 기계에서는 슬롯 3-1 이 비어 있다(포트 0x7C·0x7D 의 YM2413 은 있다). C-BIOS ROM 의 FM-BIOS 진입점은 stderr 에 한 줄을 찍는 자리표시뿐이라, FM-BIOS 를 부르는 게임은 소리가 나지 않는다. 키 클릭(포트 C bit 7)도 섞는다. 카세트 출력(bit 5)은 MIC 선으로만 가서 섞지 않는다. Konami SCC(MegaROM, 빈 SCC 카트, SCC+ 카트)도 섞는다(#69·#138·#143 을 옮겼다). SCC 레지스터 쓰기는 명령이 시작한 T-state 에 들어간다. 메모리 쓰기에 명령 안 사이클이 없어서다. 주기 8 이하로 멈춘 채널은 openMSX 처럼 주기를 쓴 때의 레벨을 잡고 있다(SCC 샘플 재생이 쓰는 방법). 디스크 인터페이스는 슬롯 3-3 에 따로 두어(#135 를 옮겼다), 디스크 게임(Snatcher, SD Snatcher)에 슬롯 2 사운드 카트를 같이 꽂는다. 게임 디스크 여섯 장(룬마스터, Europa Sensen, 삼국지 II 등)을 C-BIOS 로 띄워 옮기기 전과 견줬다. 워밍업 재생과 카트 INIT 두 길 모두, SCC·SCC+ 카트를 꽂아도 화면 모드와 디스크 호출 수가 같았다. 옮기기 전 빌드가 쓴 v12 상태 72개는 복원해 이어 돌려도 바이트까지 같았다. RAM 카트(`--ram-cart`)는 여전히 디스크와 같이 못 쓴다. C-BIOS 가 시스템 영역을 그 카트에 두는데, 워밍업 재생이 page 2·3 을 슬롯 3-2 로 옮겨 버린다. PAC SRAM 카트(#145 를 옮겼다)와 FM-PAC(0x7FF4·0x7FF5 의 YM2413, 0x7FF6 켜기, 0x7FF7 뱅크, SRAM)을 슬롯 1 에 꽂는다. FM-PAC 의 YM2413 은 MSX-MUSIC 과 다른 칩이다. 0x7FF6 bit 0 이 서면 포트 0x7C·0x7D 쓰기가 두 칩에 다 간다. MSX-AUDIO(Y8950, 포트 0xC0·0xC1)의 FM·리듬·타이머·상태·IRQ 를 더했다. ADPCM(샘플 메모리 256KB, 메모리 재생과 CPU 바이트 재생, EOS·BUF_RDY·PCM_BSY 플래그와 IRQ)도 더했다. openMSX 21.0 과 같은 자극을 주고 ADPCM 채널을 견줬다. 샘플 메모리는 의사 난수 니블과, 디코더 공식으로 인코딩한 사인파·사각파로 채웠다. 22,510 샘플 가운데 21,642 개가 같다. 나머지 868 개는 반복 없이 끝나는 샘플 둘의 마지막 구간(길이 418·451 샘플) 안에 있다. openMSX 는 에뮬레이션이 지나간 뒤에 소리를 구간째 만든다. 그때는 레지스터 07h 가 이미 0 이라 그 구간이 통째로 무음이 된다. EOS 인터럽트는 마지막 니블을 읽는 샘플에 온다. openMSX 는 니블 하나 늦게 깨고, CPU 바이트 재생의 BUF_RDY 로는 깨지 않는다. MSX-AUDIO BIOS 는 운영자가 ROM 을 줄 때 Panasonic FS-CA1 로 슬롯 1 에 꽂는다(뱅크 넷, RAM 4KB, 0x7FFF 로 켜는 포트 0xC0-0xC3, 핀 3 이 낮으면 소리). 같은 가짜 ROM 으로 C-BIOS 를 0.5초 돌린 뒤 RAM 세 바이트와 두 포트 쌍의 상태가 openMSX 21.0 과 같았다. 실제 BIOS ROM 으로는 돌려 보지 않았다. 실기 FS-CA1 의 샘플 메모리는 32KB 지만 256KB 그대로 둔다. 두 DAC(포트 0x0A 8비트, R#15-17 13비트)는 아직 없다. Moonsound(YMF278B)의 FM 부분을 포트 0xC4-0xC7 에 더했다. OPL3 합성은 ocaml-dos 것을 옮겼고 ymfm YMF262 샘플 시험도 같이 옮겼다. 레지스터 두 뱅크(OPL2 모드에서는 둘째 뱅크 쓰기가 첫 뱅크로 간다, 105h 만 빼고), 상태의 busy 비트(선택·쓰기 뒤 56 마스터 클럭), NEW2 를 처음 켠 뒤 한 번 보이는 bit 1, 타이머 둘(72x38 마스터 클럭 단위, 1/47040 T-state 까지 맞춰 1000번째 넘침도 어긋나지 않는다), IRQ 를 openMSX 21.0 YMF278B.cc·YMF262.cc 대로 했다. 소리는 33.8688 MHz/684(49516 Hz) 샘플을 T-state 격자에 놓고, 출력 A·B 의 평균을 openMSX 볼륨 17000 과 믹스 레벨 F8h 로 섞는다. 웨이브 부분(포트 0x7E·0x7F)도 더했다. NEW2 가 서야 쓰기를 받고, 읽기는 언제나 된다. 레지스터 256개, 메모리 4MB 공간(YRW801 ROM 2MB 는 운영자가 줄 때만, 샘플 RAM 512KB+128KB 는 openMSX moonsound.xml 처럼 640KB), R#3-R#6 메모리 접근, 웨이브 번호를 쓰면 12바이트 헤더를 읽어 레지스터 80h-F7h 를 덮는 것, busy(88·28·38 클럭)와 load(10000 클럭) 상태 비트를 openMSX 21.0 YMF278.cc·YMF278B.cc·MSXMoonSound.cc 대로 했다. R#2 bit 1 의 두 메모리 배치만은 openMSX 와 다르다. YMF278B 칩 선택 표와 Moonsound 배선을 따라, 128KB SRAM 이 2A0000h-2FFFFFh 에 되풀이되고 모드 1 에서는 두 SRAM 이 128KB 씩 380000h·3A0000h 에 놓인다. 소리는 슬롯 24개가 44100 Hz(768 클럭) 격자에서 8·12·16비트 샘플을 선형 보간으로 읽고, 엔벌로프(0.09375 dB 단위, -60 dB 부터 무음, 어택은 남은 거리의 1/16), TL 보간(27·13.5 샘플마다 한 단계), 댐핑, 의사 리버브, 슬롯마다 LFO(비브라토·트레몰로), 팬, 루프를 openMSX 가 Valley Bell 의 실기 녹음에 맞춘 동작대로 한다. 깊이와 LFO 속도는 데이터시트 수치를 공식으로 옮겼다. 믹스 레벨 F9h 를 쓰고, FM 부분의 1/4096 에 견줘 1/32768 로 섞는다. 그래서 믹스 단위를 1/16128 PSG 레벨로 바꿨다(모든 무게를 같은 배수로 키워 기존 샘플은 그대로다). 실제 YRW801 ROM 과 게임으로는 돌려 보지 않았다. 남은 틈: replay.exe 와 masc 는 MSX-MUSIC ROM·FM-PAC·PAC·MSX-AUDIO 를 아직 넘기지 않는다 |
| P4 | MSX2+ — V9958 (YJK/YAE 등) | MSX2+ 타이틀 확정 시 지정 |
| P5 | 동시 플레이 — masc 도구 표면, 멀티 클라이언트 키 집합 | 사람과 Keeper 가 같은 세션에서 룬 마스터 II |

통합 순서: 사람이 TUI 로 플레이(P2) → Keeper 참여(P5).

## 코어 계약 (lib/msx.mli)

- 순수: 시간·파일·난수·터미널을 코어가 스스로 읽지 않는다. `step` 호출이 시간을 진행한다.
- 결정론: 같은 상태 + 같은 입력 = 같은 프레임. `serialize`/`restore` 로 구간 재현.
- 프레임은 네이티브 해상도 RGB. 다운샘플과 렌더링은 클라이언트 몫(masc 모자이크/키티).
- 키는 논리 키 주입. `set_key` 는 자리가 있으면 true, 없으면(표 밖 글자, F6 이상) 아무것도 바꾸지 않고 false. 누가 눌렀는지(TUI 사람/keeper)는 코어 밖에서 집합으로 관리한다. 키보드 매트릭스의 정본은 openMSX `unicodemap.int`, 조이스틱 포트(PSG R#14)의 빈 값은 0x3F.
- 실시간 60fps 는 클라이언트의 선택이고, 코어의 기본은 턴제 스텝이다.

## 관전과 재생

- **재생**: `bin/replay.exe --roms DIR --cart ROM --ledger ledger.jsonl --out-dir DIR` 이 masc 가
  기록한 입력 원장(`frame, who, key, edge`)을 결정론적으로 다시 돌려 프레임을 PPM 으로 덤프한다.
  같은 카트리지 + 같은 원장 = 같은 화면(코어는 시계·난수를 안 읽는다). 사후 관전·GIF 용.
- **세이브 스테이트**: v3 봉투가 WD2793 드라이브 상태(cmd/track/sector/data/side/motor/step_out/busy/drq/intr/buf/pos/side_reg/drive_reg/intr_fired)를 저장한다(ocaml-msx #46). 복원은 냉시동으로 다시 출발하지 않는다. 쓰다 만 WRITE SECTOR 도 같은 필드(cmd·buf·pos·drq)로 이어 쓴다. v4 는 PPI(i8255) 제어 워드와 래치를 더한다. v9 는 YM2413 주소 래치와 레지스터 64개를 더한다. 소리를 켜지 않아도 쓴다. v10 은 MSX-MUSIC 이 있는지와 그 ROM 바이트를 더한다(main·sub ROM 처럼 상태에 ROM 을 싣는다). v9 이하를 복원하면 MSX-MUSIC 은 있고 ROM 은 없는 기계가 된다. v11 은 SCC+ 모드 레지스터와 SCC(파형·주기·볼륨·켜기·변형 레지스터와 그 타이머·채널마다 카운트가 0 이던 샘플과 바이트, 멈춘 채널이 잡아 둔 레벨)를 더하고, 사운드 카트 매퍼 번호 9-12 를 연다. v10 이하에는 SCC 가 없어, 복원하면 Konami SCC 카트의 SCC 는 전원을 켠 직후 상태다. v10 이하가 매퍼 9-12 를 말하면 거절한다. v12 는 슬롯 1 카트(없음·PAC·FM-PAC)를 더한다. FM-PAC 은 ROM·SRAM·두 SRAM 레지스터·켜기·뱅크·YM2413 래치와 레지스터 64개를 싣는다. v11 이하를 복원하면 슬롯 1 은 비어 있다(그때는 꽂을 수 없었다). v13 은 디스크 인터페이스를 슬롯 3-3 으로 옮기고 그것(없음·HLE 스텁·실 ROM·슬롯 2 버퍼의 스텁)과 인터슬롯 복귀마다 되돌릴 2차 슬롯을 더한다. v12 이하의 HLE 스텁은 슬롯 2 버퍼에 있었고 게임이 그 슬롯 번호를 RAM 에 들고 있어서, 디스크와 슬롯 2 버퍼가 있는 v12 이하 상태는 그 배선 그대로 복원한다. v2-v12 의 실 ROM 플래그는 ROM 을 3-3 으로 옮긴다. v14 는 MSX-AUDIO 가 꽂혔는지와 그 Y8950(레지스터 256개·주소 래치·상태·마스크·타이머 둘의 다음 오버플로)을 더한다. v13 이하를 복원하면 MSX-AUDIO 는 빠져 있다. v15 는 꽂힌 MSX-AUDIO 의 ADPCM(레지스터·재생 위치와 디코더 상태·샘플 메모리 256KB)을 더한다. v14 를 복원하면 ADPCM 은 리셋 직후 상태다(v14 의 ADPCM 은 아무것도 하지 않았다). v16 은 슬롯 1 카트에 MSX-AUDIO BIOS(ROM·RAM·뱅크·포트 켜기)를 더한다. 이 카트는 Y8950 없이 복원하지 않는다. v15 이하가 이 카트를 말하면 거절한다. v17 은 Moonsound 가 꽂혔는지와 그 FM 부분(레지스터 512개·래치·상태·마스크·NEW2 신호·busy 시각·타이머 둘)을 더한다. v16 이하를 복원하면 Moonsound 는 빠져 있다. v18 은 그 FM 부분 뒤에 웨이브 부분(래치·load 시각·레지스터 256개·슬롯 24개의 헤더·메모리 주소·ROM·샘플 RAM 640KB)을 더한다. v17 을 복원하면 웨이브 부분은 ROM 없이 전원을 켠 직후 상태다. 시간이 걸리는 WD2793(`lib/wd2793.ml`)은 구역 `fdc-timed` 에 레지스터, 드라이브 A(헤드·모터·회전 각도·읽어 둔 트랙), 진행 중인 명령과 다음 사건 시각을 싣는다. 읽다 만 READ SECTOR·쓰다 만 WRITE SECTOR 를 복원한 기계가 그대로 이어 간다. 그 전의 상태(v3-v18, 구역 `fdc`)를 복원하면 레지스터·모터·헤드 위치는 그대로이고, 옮기던 섹터는 LOST DATA 로 끝나 디스크 ROM 이 그 섹터를 다시 읽는다. 도는 중인 VDP 명령은 구역 `vdp-engine` 에 다음 VRAM 접근과 그 시각, 줄 안의 위치, CPU 가 잡은 슬롯을 싣는다. 그 전의 상태(구역 `vdp-command-time` 이거나 구역 없음)는 명령의 결과를 이미 다 쓴 것이라, 복원하면 명령이 끝나 있다.
- **라이브 관전**: masc TUI `&` 화면이 서버 프레임을 받아 그린다 (RFC-0439 §3.7, masc PR).

## 클라이언트

- `bin/msx_demo` — 터미널 half-block 데모. 지금은 스텁 패턴.
- masc TUI 스펙테이터 탭 — opam path pin 으로 소비. `image_mosaic`/키티 그래이픽으로 중계. ROM 은 `MSX_ROMS`(C-BIOS 디렉터리)·`MSX_CART`(카트리지 한 장) 환경변수.
- keeper 도구 — masc 어휘 라우팅 규칙(variant 라우팅과 `all` 광고 일치)을 따라 등록.

## 원칙

- 하네스 먼저: zexall(P0), 프레임 회귀 덤프(P1~), savestate 왕복 테스트. 렌더·입력 계약은 `dune test` 의 sprite/keyboard/g2 테스트가 포트 경로로 판정한다.
- savestate 포맷은 버전 태그 + 하드컷. 옛 포맷용 변환기·리더를 만들지 않는다.
- 오디오: 코어는 샘플 버퍼만 채운다. 스피커로 내보내는 건 클라이언트 몫.
  - 소리는 관찰자 상태다. 합성기는 세이브 스테이트에 들어가지 않는다. 복원한 기계는 소리가 꺼진 채 시작한다.
  - 시간은 Z80 T-state 다. PSG 틱(16 T-state), YM2413 샘플(72 T-state), 출력 샘플 모두 T-state 0 에서 시작하는 격자에 놓인다.
  - 출력 샘플은 섞은 레벨을 sinc 저역 필터로 거른 값이다. 출력 rate 절반보다 빠른 소리는 접혀 들어오지 않는다. 거기서 최근 23ms 평균을 뺀다. 그래서 소리는 0 을 중심으로 흔들리고, 오래 멈춘 레벨은 0 이 된다.

## 참조

- [V9938 Application Manual (grauw)](https://map.grauw.nl/resources/video/v9938/v9938.xhtml)
- [msx_rs — V9938 command engine 참고 구현 (Rust)](https://github.com/joskwanten/msx_rs)
- [openMSX VDP VRAM 타이밍 문서](https://openmsx.org/vdp-vram-timing/vdp-timing.html)
- [antirez — zexall 통과하는 Z80 (1,200줄 C)](https://antirez.com/news/160), [superzazu/z80](https://github.com/superzazu/z80)
- [C-BIOS](https://cbios.sourceforge.net/)
- [MSX2 Technical Handbook 5장 — PSG 레지스터와 주기 공식](https://konamiman.github.io/MSX2-Technical-Handbook/md/Chapter5a.html), [NESdev — Sunsoft 5B(YM2149 계열) 볼륨·노이즈](https://www.nesdev.org/wiki/Sunsoft_5B_audio)
- openMSX 21.0 — `test/psg`·`test/ym2413` 비교 픽스처를 만든 블랙박스. 코드는 가져오지 않았다
