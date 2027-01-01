type color = Red | Black
type tree = Empty | Node of color * tree * int * tree

let balance color left key right =
  match color, left, key, right with
  | Black, Node (Red, Node (Red, a, x, b), y, c), z, d
  | Black, Node (Red, a, x, Node (Red, b, y, c)), z, d
  | Black, a, x, Node (Red, Node (Red, b, y, c), z, d)
  | Black, a, x, Node (Red, b, y, Node (Red, c, z, d)) -> Node (Red, Node (Black, a, x, b), y, Node (Black, c, z, d))
  | _ -> Node (color, left, key, right)

let insert key tree =
  let rec go tree =
    match tree with
    | Empty -> Node (Red, Empty, key, Empty)
    | Node (color, left, k, right) ->
      if key < k then balance color (go left) k right
      else if key > k then balance color left k (go right)
      else tree
  in
  match go tree with
  | Node (_, left, k, right) -> Node (Black, left, k, right)
  | Empty -> Empty

let rec fold f state = function
  | Empty -> state
  | Node (_, left, k, right) -> fold f (f (fold f state left) k) right

let () =
  let tree = ref Empty and kept = ref [] in
  for i = 1 to 1000000 do
    tree := insert ((i * 7919) mod 1000003) !tree;
    if i mod 100000 = 0 then kept := !tree :: !kept
  done;
  List.iter (fun s -> Printf.printf "%d\n" (fold (fun a k -> (a + k) mod 1000003) 0 s)) (!tree :: !kept)
