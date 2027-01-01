(* 스프라이트 규칙 — VDP 구조체와 무관한 순수 함수. 화면 렌더러와 S#0 플래그
   계산이 같은 줄 선택과 패턴 기하를 쓰도록 한 곳에 둔다.

   모드 1 (SCREEN 1~3): 속성 4바이트(Y, X, 패턴, 컬러+EC), 0xD0 에서 끝, 한
   줄에 4개. 모드 2 (SCREEN 4~7): 속성 4바이트(Y, X, 패턴, 예약), 0xD8 에서
   끝, 한 줄에 8개, 컬러는 패턴 행마다 한 바이트(컬러 테이블).
   맨 윗줄은 Y+1 이고 줄 번호는 256 으로 감긴다. 16×16 패턴은 번호 하위
   2비트를 버리고 왼쪽 반 바이트 0..15, 오른쪽 반 바이트 16..31 이다.
   위치·플래그 규칙은 openMSX 와 같은 최소 ROM 으로 맞췄다. *)

type mode = Mode1 | Mode2

type env = {
  regs : int array;
  vr : int -> int;  (* 논리 VRAM 주소 → 바이트 *)
  mode : mode;
}

type row = {
  index : int;
  x0 : int;  (* 맨 왼쪽 점의 x. EC 로 음수가 될 수 있다. *)
  bits : int;  (* edge 비트, 맨 왼쪽 점이 최상위 비트 *)
  colour : int;
  cc : bool;  (* 모드 2: 번호가 앞선 스프라이트 픽셀과 OR *)
  ic : bool;  (* 모드 2: 충돌 무시 *)
}

let terminator = function Mode1 -> 0xd0 | Mode2 -> 0xd8
let max_per_line = function Mode1 -> 4 | Mode2 -> 8
let size16 e = e.regs.(1) land 0x02 <> 0
let edge e = if size16 e then 16 else 8
let step e = if e.regs.(1) land 0x01 <> 0 then 2 else 1
let height e = edge e * step e

(* 모드 2 속성·컬러 테이블 주소 = (R#11<<15 | R#5<<7 | 0x7F) & (오프셋 | ~0x3FF).
   R#5 의 bit2..0 이 1 이어야 속성(+0x200)·컬러 테이블이 서로 다른 자리에
   선다. 0 이면 그 비트가 오프셋을 지워 두 테이블이 같은 128바이트로 접힌다
   (openMSX VDP::updateSpriteAttributeBase). *)
let table_addr e offset =
  let mask = (e.regs.(11) lsl 15) lor (e.regs.(5) lsl 7) lor 0x7f in
  mask land (offset lor lnot 0x3ff)

let attr_addr e i k =
  match e.mode with
  | Mode1 -> ((e.regs.(5) land 0x7f) lsl 7) + (i * 4) + k
  | Mode2 -> table_addr e (0x200 + (i * 4) + k)

let colour_addr e i row = table_addr e ((i * 16) + row)

let pattern_base e =
  match e.mode with
  | Mode1 -> (e.regs.(6) land 0x07) lsl 11
  | Mode2 -> (e.regs.(6) land 0x3f) lsl 11

(* 속성 테이블에서 목록에 든 번호들. *)
let entries e =
  let rec go i acc =
    if i = 32 || e.vr (attr_addr e i 0) = terminator e.mode then List.rev acc
    else go (i + 1) (i :: acc)
  in
  go 0 []

let attribute e i k = e.vr (attr_addr e i k)
let top e i = (attribute e i 0 + 1) land 0xff

let colour_byte e i row =
  match e.mode with
  | Mode1 -> attribute e i 3
  | Mode2 -> e.vr (colour_addr e i row)

let row_of e i line =
  let row = ((line - top e i) land 0xff) / step e in
  let cb = colour_byte e i row in
  let pat = attribute e i 2 in
  let pbase = pattern_base e + ((if size16 e then pat land 0xfc else pat) * 8) in
  let bits =
    if size16 e then (e.vr (pbase + row) lsl 8) lor e.vr (pbase + 16 + row)
    else e.vr (pbase + row)
  in
  {
    index = i;
    x0 = attribute e i 1 - (if cb land 0x80 <> 0 then 32 else 0);
    bits;
    colour = cb land 0x0f;
    cc = e.mode = Mode2 && cb land 0x40 <> 0;
    ic = e.mode = Mode2 && cb land 0x20 <> 0;
  }

(* [line] 에 걸리는 스프라이트 중 표시되는 앞쪽 몇 개의 행 정보(번호 순). *)
let displayed e indices line =
  (* R#23 은 스프라이트도 배경과 같이 옮긴다: 화면 줄 [line] 에는 줄
     (line + R#23) mod 256 에 걸린 스프라이트가 보인다 (openMSX
     SpriteChecker 의 displayDelta). *)
  let line = (line + e.regs.(23)) land 0xff in
  let h = height e in
  let on = List.filter (fun i -> (line - top e i) land 0xff < h) indices in
  let limit = max_per_line e.mode in
  let rec take n = function
    | x :: rest when n > 0 -> x :: take (n - 1) rest
    | _ -> []
  in
  List.map (fun i -> row_of e i line) (take limit on)

(* 켜진 점마다 x 를 [f] 에 준다(MAG 로 늘어난 점 포함, 화면 밖도 포함). *)
let iter_dots e r f =
  let edge = edge e and step = step e in
  for b = 0 to edge - 1 do
    if (r.bits lsr (edge - 1 - b)) land 1 = 1 then
      for mx = 0 to step - 1 do
        f (r.x0 + (b * step) + mx)
      done
  done

(* 컬러 0 은 TP(R#8 bit5)=0 이면 투명이고 1 이면 팔레트 0 으로 그려진다. *)
let drawn ~opaque0 r = r.colour <> 0 || opaque0

(* 스프라이트 [r] 의 점이 x 에 있는가 (MAG 로 늘어난 점 포함). *)
let covers e r x =
  let edge = edge e and step = step e in
  let d = x - r.x0 in
  d >= 0 && d < edge * step && (r.bits lsr (edge - 1 - (d / step))) land 1 = 1

(* 한 줄의 스프라이트 픽셀. [px] 는 길이 256, 투명은 -1. [rows] 는 번호 순이고
   번호가 낮은 쪽이 위다. 모드 2 의 CC 규칙(openMSX SpriteConverter::drawMode2):
   앞쪽에 CC=0 스프라이트가 없는 CC=1 스프라이트는 보이지 않고, 그 밖의
   스프라이트의 점은 바로 뒤에 이어지는 CC=1 스프라이트들 가운데 같은 점을 켠
   것의 컬러와 OR 된다. CC=0 스프라이트가 사이에 끼면 OR 는 거기서 끊긴다. *)
let paint e ~opaque0 rows px =
  Array.fill px 0 (Array.length px) (-1);
  let rec skip_leading_cc = function r :: rest when r.cc -> skip_leading_cc rest | l -> l in
  let rows = Array.of_list (skip_leading_cc rows) in
  for i = Array.length rows - 1 downto 0 do
    let r = rows.(i) in
    if drawn ~opaque0 r then
      iter_dots e r (fun x ->
          if x >= 0 && x < 256 then begin
            let colour = ref r.colour in
            let j = ref (i + 1) in
            while !j < Array.length rows && rows.(!j).cc do
              if covers e rows.(!j) x then colour := !colour lor rows.(!j).colour;
              incr j
            done;
            px.(x) <- !colour
          end)
  done

type check = {
  stop : int;  (* the number of the end marker, 32 without one *)
  over : int option;  (* the first sprite past those a line can show *)
  collision : int option;  (* the leftmost x where two of those shown overlap *)
}

(* What the VDP finds of the sprites of display line [line]. Colour 0 with TP
   clear, CC and IC keep a sprite out of collisions, and so does a place outside
   the picture. *)
let check e ~opaque0 ~line =
  let row = (line + e.regs.(23)) land 0xff in
  let h = height e and limit = max_per_line e.mode in
  let rec find i shown count over =
    if i = 32 then (32, shown, over)
    else begin
      let y = e.vr (attr_addr e i 0) in
      if y = terminator e.mode then (i, shown, over)
      else if (row - y - 1) land 0xff >= h then find (i + 1) shown count over
      else if count < limit then find (i + 1) (i :: shown) (count + 1) over
      else find (i + 1) shown count (if over = None then Some i else over)
    end
  in
  let stop, shown, over = find 0 [] 0 None in
  let collision =
    match shown with
    | [] | [ _ ] -> None
    | _ ->
      let seen = Array.make 256 false and leftmost = ref 256 in
      List.iter
        (fun i ->
          let r = row_of e i row in
          if drawn ~opaque0 r && (not r.cc) && not r.ic then
            iter_dots e r (fun x ->
                if x >= 0 && x < !leftmost then
                  if seen.(x) then leftmost := x else seen.(x) <- true))
        shown;
      if !leftmost = 256 then None else Some !leftmost
  in
  { stop; over; collision }
