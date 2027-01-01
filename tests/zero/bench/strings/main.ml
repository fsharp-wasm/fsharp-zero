let () =
  let total = ref 0 in
  for round = 1 to 40 do
    let names = List.init 20000 (fun i -> "item-" ^ string_of_int ((i + 1) * round)) in
    let parts = String.split_on_char ',' (String.concat "," names) in
    List.iter
      (fun part ->
        let n = String.length part in
        total := (!total + n + if part.[n - 1] = '7' then 1 else 0) mod 1000003)
      parts
  done;
  Printf.printf "%d\n" !total
