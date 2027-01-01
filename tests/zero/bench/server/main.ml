type tree = Leaf | Node of tree * int * tree

let rec make depth key =
  if depth = 0 then Leaf else Node (make (depth - 1) (2 * key), key, make (depth - 1) ((2 * key) + 1))

let rec sum = function Leaf -> 0 | Node (l, k, r) -> (sum l + k + sum r) mod 1000003

type session = { id : int; headers : (int * int) list; data : tree }

let request i =
  { id = i;
    headers = List.init 20 (fun h -> (h + 1, i + h + 1));
    data = make (if i mod 1000 = 0 then 14 else 3) (i mod 100) }

let () =
  let cache = Array.make 20000 { id = 0; headers = []; data = Leaf } in
  let latencies = Array.make 1000000 0 in
  let total = ref 0 and requests = 200000 in
  for i = 1 to requests do
    let start = Unix.gettimeofday () in
    let session = request i in
    total :=
      (!total + sum session.data
      + (List.fold_left (fun a (_, v) -> a + v) 0 session.headers mod 1000)
      + (cache.((i * 7) mod 20000).id mod 1000))
      mod 1000003;
    cache.(i mod 20000) <- session;
    let micros = int_of_float ((Unix.gettimeofday () -. start) *. 1e6) in
    let slot = max 0 (min micros 999999) in
    latencies.(slot) <- latencies.(slot) + 1
  done;
  let seen = ref 0 and p999 = ref (-1) and longest = ref 0 in
  Array.iteri
    (fun micros n ->
      seen := !seen + n;
      if !p999 < 0 && !seen >= requests - (requests / 1000) then p999 := micros;
      if n > 0 then longest := micros)
    latencies;
  Printf.printf "%d\n" !total;
  Printf.eprintf "latency %d %d\n" !p999 !longest
