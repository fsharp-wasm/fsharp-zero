type tree = Leaf | Node of tree * tree

let rec make depth = if depth = 0 then Leaf else Node (make (depth - 1), make (depth - 1))
let rec check = function Leaf -> 0 | Node (l, r) -> 1 + check l + check r

let () =
  let deepest = 21 in
  let long_lived = make deepest in
  let depth = ref 4 in
  while !depth <= deepest do
    let rounds = 1 lsl (deepest - !depth + 4) in
    let total = ref 0 in
    for _ = 1 to rounds do
      total := !total + check (make !depth)
    done;
    Printf.printf "%d %d %d\n" rounds !depth !total;
    depth := !depth + 2
  done;
  Printf.printf "%d\n" (check long_lived)
