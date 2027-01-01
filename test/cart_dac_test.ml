(* The DAC of the Majutsushi cartridge: writes to 0x5000-0x5FFF put it out, the
   sound mixes it, a save keeps it. *)

let check name cond = if not cond then failwith name
let rate = 44100

(* Page 0 and 3 on RAM (3-2), pages 1 and 2 on the cartridge. *)
let machine ?(mapper = Msx.Majutsushi) code =
  let t =
    Msx.create_with ~msx_music:false
      ~machine:{ Msx.ram_kb = 64; vram_kb = 128; roms = [ ""; ""; "" ] }
  in
  Msx.load_cartridge ~mapper t (String.make 0x20000 '\000');
  Msx.port_out t 0xaa 0x50;
  Msx.port_out t 0xa8 0xff;
  Msx.mem_write t 0xffff 0xaa;
  List.iteri (fun i segment -> Msx.port_out t (0xfc + i) segment) [ 3; 2; 1; 0 ];
  List.iteri (fun i b -> Msx.mem_write t i b) code;
  Msx.port_out t 0xa8 0xeb;
  t

let jr_self = [ 0x18; 0xfe ]

(* LD A,0xFF; loop: LD (0x5ABC),A; LD B,0; DJNZ $; CPL; JR loop *)
let square = [ 0x3e; 0xff; 0x32; 0xbc; 0x5a; 0x06; 0x00; 0x10; 0xfe; 0x2f; 0x18; 0xf6 ]

let samples t =
  match Msx.take_audio t with
  | None -> failwith "no sound"
  | Some b -> Array.init (Bytes.length b / 2) (fun i -> Bytes.get_int16_le b (2 * i))

let play ?(rate = rate) t ~frames =
  Msx.start_audio t ~rate;
  Msx.step t ~frames;
  samples t

let restored t =
  match Msx.restore ~state:(Msx.serialize t) with Ok r -> r | Error e -> failwith e

(* 864/63 of a PSG level unit a step *)
let high = 1742 (* 127 steps *)
let low = -1755 (* -128 steps *)

let holds what expected t =
  let s = play ~rate:Msx_audio.clock_hz t ~frames:1 in
  check what (Array.length s > 700 && Array.for_all (( = ) expected) s)

let () =
  let after ?mapper writes =
    let t = machine ?mapper jr_self in
    List.iter (fun (a, v) -> Msx.mem_write t a v) writes;
    t
  in
  holds "a new cart is silent" 0 (after []);
  holds "0xFF at 0x5000" high (after [ (0x5000, 0xff) ]);
  holds "0x00 at 0x5FFF" low (after [ (0x5fff, 0x00) ]);
  holds "0x80 is the middle" 0 (after [ (0x5000, 0xff); (0x5000, 0x80) ]);
  holds "0x4FFF and 0x6000 are not the DAC" high
    (after [ (0x5000, 0xff); (0x4fff, 0); (0x6000, 0) ]);
  holds "Konami's mapper has no DAC" 0 (after ~mapper:Msx.Konami [ (0x5000, 0xff) ]);
  let t = after [ (0x5000, 0xff) ] in
  holds "a save keeps the level" high (restored t);
  Msx.start_audio t ~rate:Msx_audio.clock_hz;
  Msx.step t ~frames:1;
  ignore (samples t);
  Msx.load_cartridge ~mapper:Msx.Konami t (String.make 0x20000 '\000');
  Msx.step t ~frames:1;
  check "the DAC leaves with its cart" (Array.for_all (( = ) 0) (samples t));
  (* a program writes it: 3359 T-states a half wave *)
  let t = machine square in
  let s = play ~rate:Msx_audio.clock_hz t ~frames:4 in
  let count p = Array.fold_left (fun n v -> if p v then n + 1 else n) 0 s in
  let highs = count (( = ) high) and lows = count (( = ) low) in
  check "the wave stands at its two levels" (highs + lows > Array.length s * 9 / 10);
  check "as long at each" (abs (highs - lows) < 4000);
  (* with sound started late, or on a restored machine, the same samples *)
  let r = restored t in
  let a = play t ~frames:4 and b = play r ~frames:4 in
  check "a restored machine plays on" (Array.exists (fun v -> abs v > 500) a && a = b);
  print_endline "cart_dac_test: ok"
