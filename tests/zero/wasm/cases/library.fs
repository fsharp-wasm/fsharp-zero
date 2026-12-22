/// List, Array, Seq, Result and ValueOption functions against FSharp.Core
module Library

let private show (name: string) (value: 'a) = printfn "%s %A" name value

let private attempt (name: string) (f: unit -> 'a) =
    try
        show name (f ())
    with e ->
        printfn "%s raised %s" name e.Message

[<EntryPoint>]
let main _ =
    let l = [ 5; 3; 8; 1; 3 ]
    let other = [ 1; 2; 3; 4; 5 ]
    show "empty" (List.length List.empty<int> + Array.length Array.empty<string> + Seq.length Seq.empty<int>)
    attempt "exactlyOne" (fun () -> List.exactlyOne [ 1 ] + Array.exactlyOne [| 2 |] + Seq.exactlyOne [ 3 ])
    attempt "exactlyOne2" (fun () -> List.exactlyOne l)
    show "tryExactlyOne" (List.tryExactlyOne l, Array.tryExactlyOne [| 1 |], Seq.tryExactlyOne [])
    show "average" (List.average [ 1.0; 2.0; 4.0 ], Array.averageBy float [| 1; 2 |], Seq.average [ 2.5 ])
    attempt "average0" (fun () -> List.average ([]: float list))
    List.iteri2 (printfn "%d:%d:%d") l other
    Array.iter2 (printfn "%d+%d") [| 1; 2 |] [| 3; 4 |]
    show "fold2" (List.fold2 (fun s a b -> s + a * b) 0 l other, Array.foldBack2 (fun a b s -> a - b + s) [| 1; 2 |] [| 5; 7 |] 100)
    show "zip3" (List.zip3 [ 1; 2 ] [ "a"; "b" ] [ true; false ])
    show "map3" (Array.map3 (fun a b c -> a + b + c) [| 1 |] [| 2 |] [| 3 |], Seq.toList (Seq.map2 (+) l other))
    show "unzip3" (List.unzip3 [ (1, "a", 'x'); (2, "b", 'y') ])
    show "mapi2" (List.mapi2 (fun i a b -> i * a * b) l other)
    show "exists2" (List.exists2 (=) l other, Array.forall2 (<) [| 1 |] [| 2 |])
    show "compareWith" (List.compareWith compare l other, Array.compareWith compare [| 1 |] [| 1; 2 |])
    show "mapFold" (List.mapFold (fun s x -> x * 2, s + x) 0 l)
    show "mapFoldBack" (Array.mapFoldBack (fun x s -> x * 2, s + x) [| 1; 2; 3 |] 0)
    show "scanBack" (List.scanBack (+) l 0, Seq.toList (Seq.scanBack (+) [ 1; 2 ] 0))
    show "reduceBack" (List.reduceBack (-) l, Array.reduceBack (-) [| 10; 4; 1 |])
    show "back" (List.findBack (fun x -> x > 2) l, List.tryFindIndexBack ((=) 3) l, Array.findIndexBack ((=) 5) [| 5; 1 |])
    show "unfold" (List.unfold (fun s -> if s > 20 then None else Some(s, s * 2)) 1)
    show "chunk" (List.chunkBySize 2 l, Array.chunkBySize 3 [| 1; 2; 3; 4 |], Seq.toList (Seq.chunkBySize 2 l))
    show "splitInto" (List.splitInto 3 other, Array.splitInto 7 [| 1; 2 |])
    show "windowed" (List.windowed 3 other, Array.windowed 9 [| 1 |])
    show "allPairs" (List.allPairs [ 1; 2 ] [ 'a'; 'b' ])
    show "except" (List.except [ 3 ] l, Array.except [ 1 ] [| 1; 2; 2 |])
    show "insert" (List.insertAt 1 99 l, List.insertManyAt 5 [ 7; 7 ] l, Seq.toList (Seq.insertAt 0 0 l))
    show "remove" (List.removeAt 0 l, Array.removeManyAt 1 3 [| 1; 2; 3; 4; 5 |], List.updateAt 2 0 l)
    attempt "removeAt" (fun () -> List.removeAt 9 l)
    show "transpose" (List.transpose [ [ 1; 2 ]; [ 3; 4 ]; [ 5; 6 ] ])
    show "splitAt" (Array.splitAt 2 [| 1; 2; 3 |])
    show "whiles" (Array.takeWhile (fun x -> x > 2) (List.toArray l), Array.skipWhile (fun x -> x > 2) (List.toArray l))
    show "replicate" (Array.replicate 3 "x", List.ofSeq (Seq.replicate 2 1))
    let a = [| 3; 1; 2 |]
    Array.sortInPlaceBy (fun x -> -x) a
    show "sortInPlaceBy" a
    show "seq" (Seq.toList (Seq.tail l), Seq.tryFindIndex ((=) 8) l, Seq.toList (Seq.windowed 2 [ 1; 2; 3 ]))

    let ok: Result<int, string> = Ok 3
    let bad: Result<int, string> = Error "no"
    show "result" [ Result.map ((+) 1) ok; Result.map ((+) 1) bad; Result.bind (fun x -> Error(string x)) ok ]
    show "resultQueries" (Result.isOk ok, Result.isError ok, Result.defaultValue 0 bad, Result.toOption ok)
    show "mapError" (Result.mapError String.length bad)

    let v = ValueSome 4
    show "voption" (ValueOption.defaultValue 0 v, ValueOption.isNone v, ValueOption.map ((*) 2) v, ValueOption.toList v)
    show "option" (Option.toArray (Some 1), Option.map3 (fun a b c -> a + b + c) (Some 1) (Some 2) (Some 3), Option.ofObj "s")
    0
