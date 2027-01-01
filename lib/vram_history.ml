(* One entry a write: the address above the eight bits of the byte that went. *)
type frame = { mutable entries : int array; mutable count : int }

type t = {
  mutable last : frame;
  mutable this : frame;
  mutable first : int;  (* the number of the first write in [this] *)
}

(* The arrays grow to the most writes a frame has had. *)
let empty () = { entries = Array.make 1024 0; count = 0 }
let create () = { last = empty (); this = empty (); first = 0 }
let written t = t.first + t.this.count

let record t a old =
  let f = t.this in
  if f.count = Array.length f.entries then
    f.entries <- Array.append f.entries (Array.make f.count 0);
  f.entries.(f.count) <- (a lsl 8) lor Char.code old;
  f.count <- f.count + 1

let start_frame t =
  let spent = t.last in
  t.first <- written t;
  t.last <- t.this;
  spent.count <- 0;
  t.this <- spent

let take_back t vram ~from ~until =
  let oldest = t.first - t.last.count in
  for n = from - 1 downto max until oldest do
    let entry =
      if n >= t.first then t.this.entries.(n - t.first) else t.last.entries.(n - oldest)
    in
    Bytes.set vram (entry lsr 8) (Char.chr (entry land 0xff))
  done
