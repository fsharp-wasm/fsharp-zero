let () =
  let items = ref (List.init 100000 Fun.id) in
  let total = ref 0 in
  for round = 1 to 300 do
    items := !items |> List.map (fun x -> (x + round) mod 1000003) |> List.filter (fun x -> x >= 0) |> List.rev;
    total := (!total + List.hd !items) mod 1000003
  done;
  Printf.printf "%d %d\n" !total (List.fold_left (fun a x -> (a + x) mod 1000003) 0 !items)
