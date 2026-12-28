// recursive functions inside generic ones: each instance of the outer one has one of each inner one
let split<'a> (n: int) (items: 'a list) : 'a list * 'a list =
    let rec loop n taken rest =
        match rest with
        | head :: tail when n > 0 -> loop (n - 1) (head :: taken) tail
        | _ -> List.rev taken, rest

    loop n [] items

/// two inner functions that call each other, one of them generic on its own as well
let interleave<'a> (items: 'a list) (separator: 'a) : 'a list =
    let rec pair (mark: 'b) (values: 'b list) : 'b list =
        match values with
        | [] -> []
        | head :: tail -> head :: after mark tail

    and after (mark: 'c) (values: 'c list) : 'c list =
        match values with
        | [] -> []
        | _ -> mark :: pair mark values

    pair separator items

let count<'a> (items: 'a list) =
    let rec walk (seen: 'a list) total =
        match seen with
        | [] -> total
        | _ :: tail ->
            let rec same (x: 'b) depth = if depth = 0 then x else same x (depth - 1)
            walk (same tail 3) (total + 1)

    walk items 0

[<EntryPoint>]
let main _ =
    printfn "%A" (split 2 [ 1; 2; 3; 4 ])
    printfn "%A" (split 1 [ "a"; "b" ])
    printfn "%A %A" (interleave [ 1; 2; 3 ] 0) (interleave [ "x"; "y" ] ",")
    printfn "%d %d" (count [ 1; 2; 3 ]) (count [ 'a', 1; 'b', 2 ])
    0
