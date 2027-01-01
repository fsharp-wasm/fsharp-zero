type node = { value : int; mutable next : node option; mutable back : node option }

let ring first size =
  let head = { value = first; next = None; back = None } in
  let last = ref head in
  for i = 1 to size - 1 do
    let next = { value = first + i; next = None; back = Some !last } in
    !last.next <- Some next;
    last := next
  done;
  !last.next <- Some head;
  head.back <- Some !last;
  head

let rec walk from steps total =
  if steps = 0 then total
  else
    match from.next with
    | Some next -> walk next (steps - 1) ((total + from.value) mod 1000003)
    | None -> total

let () =
  let kept = ring 0 1000 in
  let total = ref 0 in
  for round = 1 to 1000000 do
    total := (!total + walk (ring round 5) 7 0) mod 1000003
  done;
  Printf.printf "%d %d\n" !total (walk kept 3000 0)
