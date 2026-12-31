let ticks_per_line = 1368

(* Two lines of slots and counts, so that a search from anywhere in the first
   line ends inside the second. *)
let span = 2 * ticks_per_line

type table = {
  slots : int array;
  first : int array;  (* first.(t): the index in [slots] of the first at or after t *)
  counted : int array;  (* the ticks up to t that the VDP counts, see [make] *)
  engine_lead : int;
  late_lead : int;
  plain : int list;
}

(* The VDP stretches a few memory cycles of the horizontal blanking to fill the
   line up to 1368 ticks, and what it counts while it waits for a slot leaves
   the stretch out. [stretched] lists the tick at which such a cycle ends and
   how many ticks it is longer.

   [engine_lead] is added to every wait of the command engine: with sprites on
   the engine asks for its slot a tick earlier.

   A CPU access needs [late_lead] ticks more for a slot that is not one of the
   [plain] ones. Where [late_lead] is 0 every slot is plain. *)
let make ?(stretched = []) ?(engine_lead = 0) ?(late_lead = 0) ?(plain = []) line =
  let slots = Array.append line (Array.map (( + ) ticks_per_line) line) in
  let first = Array.make span 0 in
  let next = ref 0 in
  for t = 0 to span - 1 do
    while !next < Array.length slots && slots.(!next) < t do incr next done;
    first.(t) <- !next
  done;
  let counted = Array.make span 0 in
  for t = 1 to span - 1 do
    let longer = Option.value (List.assoc_opt (t mod ticks_per_line) stretched) ~default:0 in
    counted.(t) <- counted.(t - 1) + 1 - longer
  done;
  { slots; first; counted; engine_lead; late_lead; plain }

let screen_off =
  make
    ~stretched:[ (1334, 2); (1344, 2) ]
    [| 0; 8; 16; 24; 32; 40; 48; 56; 64; 72; 80; 88; 96; 104; 112; 120;
       164; 172; 180; 188; 196; 204; 212; 220; 228; 236; 244; 252; 260; 268; 276;
       292; 300; 308; 316; 324; 332; 340; 348; 356; 364; 372; 380; 388; 396; 404;
       420; 428; 436; 444; 452; 460; 468; 476; 484; 492; 500; 508; 516; 524; 532;
       548; 556; 564; 572; 580; 588; 596; 604; 612; 620; 628; 636; 644; 652; 660;
       676; 684; 692; 700; 708; 716; 724; 732; 740; 748; 756; 764; 772; 780; 788;
       804; 812; 820; 828; 836; 844; 852; 860; 868; 876; 884; 892; 900; 908; 916;
       932; 940; 948; 956; 964; 972; 980; 988; 996; 1004; 1012; 1020; 1028; 1036; 1044;
       1060; 1068; 1076; 1084; 1092; 1100; 1108; 1116; 1124; 1132; 1140; 1148; 1156; 1164; 1172;
       1188; 1196; 1204; 1212; 1220; 1228;
       1268; 1276; 1284; 1292; 1300; 1308; 1316; 1324; 1334; 1344; 1352; 1360 |]

let sprites_off =
  make
    ~stretched:[ (1332, 2); (1342, 2) ]
    [| 6; 14; 22; 30; 38; 46; 54; 62; 70; 78; 86; 94; 102; 110; 118;
       162; 170; 182; 188; 214; 220; 246; 252; 278;
       310; 316; 342; 348; 374; 380; 406;
       438; 444; 470; 476; 502; 508; 534;
       566; 572; 598; 604; 630; 636; 662;
       694; 700; 726; 732; 758; 764; 790;
       822; 828; 854; 860; 886; 892; 918;
       950; 956; 982; 988; 1014; 1020; 1046;
       1078; 1084; 1110; 1116; 1142; 1148; 1174;
       1206; 1212; 1266; 1274; 1282; 1290; 1298; 1306; 1314; 1322; 1332; 1342; 1350; 1358; 1366 |]

let sprites_on =
  make
    ~stretched:[ (1330, 2); (1337, 1); (1348, 1) ]
    ~engine_lead:1 ~late_lead:2 ~plain:[ 162; 170 ]
    [| 28; 92; 162; 170; 188; 220; 252; 316; 348; 380; 444; 476; 508; 572; 604; 636;
       700; 732; 764; 828; 860; 892; 956; 988; 1020; 1084; 1116; 1148; 1212; 1264; 1330 |]

let counted_between table ~from ~ticks = table.counted.(from + ticks) - table.counted.(from)

(* The first slot from [from + ticks] on that [serves], in ticks from [from].
   What the VDP counts is never more than what passes, so no slot before that
   is far enough. *)
let search table ~from ~ticks ~serves =
  let rec go i = if serves i then table.slots.(i) - from else go (i + 1) in
  go table.first.(from + ticks)

(* A slot 6 ticks after the one before is the second half of the same memory
   access window. The CPU cannot be served in it, and an access of the engine
   there ends a tick late. *)
let tight_gap = 6
let is_tight table i = i > 0 && table.slots.(i) - table.slots.(i - 1) = tight_gap

let engine_slot table ~tick ~wait =
  let i = table.first.(tick) in
  let delay = if table.slots.(i) = tick && is_tight table i then 1 else 0 in
  let from = tick + delay and ticks = wait + table.engine_lead in
  delay
  + search table ~from ~ticks ~serves:(fun i ->
        counted_between table ~from ~ticks:(table.slots.(i) - from) >= ticks)

let next_slot table ~tick = search table ~from:tick ~ticks:1 ~serves:(fun _ -> true)

let is_late table slot =
  table.late_lead > 0 && not (List.mem (slot mod ticks_per_line) table.plain)

(* The CPU's slot is this many ticks after the VDP registers its access. *)
let cpu_wait = 16

(* When the first slot the CPU could have had is a tight one, this many ticks
   away, the VDP spends it on a read of no use and serves the CPU in the next. *)
let dummy_read_from = 18
let dummy_read_to = 21

(* The VDP has room for one CPU access. The room is free again a tick after a
   plain slot, and a tick before a late one. *)
let room_after table slot = if is_late table slot then -1 else 1

let has_room table ~tick = function
  | None -> true
  | Some last ->
    let since =
      if last > 0 then -counted_between table ~from:tick ~ticks:last
      else
        let slot = (tick + last + ticks_per_line) mod ticks_per_line in
        counted_between table ~from:slot ~ticks:(-last)
    in
    since >= room_after table (tick + last + ticks_per_line)

let cpu_slots table ~tick ~last =
  if not (has_room table ~tick last) then []
  else begin
    let far_enough i =
      let slot = table.slots.(i) in
      let lead = if is_late table slot then table.late_lead else 0 in
      counted_between table ~from:tick ~ticks:(slot - tick) >= cpu_wait + lead
    in
    let slot serves = search table ~from:tick ~ticks:cpu_wait ~serves in
    let served = slot (fun i -> far_enough i && not (is_tight table i)) in
    let any = slot far_enough in
    if any <> served && any >= dummy_read_from && any <= dummy_read_to then [ any; served ]
    else [ served ]
  end
