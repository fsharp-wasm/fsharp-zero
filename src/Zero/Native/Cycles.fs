/// Which types of a program can form a cycle, and only they are watched by the collector.  A cycle is closed by writing
/// into a value that exists, so it runs through a field that something writes (or an element of an array): a type is a
/// candidate if it lies on a cycle of the graph of types that has such an edge.  Immutable data, and lists, whose tails
/// are written only while they are built, never pay.
module internal FSharp.Zero.Wasm.Cycles

open System
open System.Collections.Generic
open WasmGc.Core.AST

/// a reference a value of one type can have to a value of another
type private Edge =
    { Target: int
      Field: string
      Written: bool }

/// the strongly connected components of the graph on `0 .. count - 1` (Tarjan)
let private components (count: int) (edges: Edge list[]) : int[] =
    let index = Array.create count -1
    let low = Array.zeroCreate<int> count
    let component' = Array.create count -1
    let pending = Stack<int>()
    let mutable next = 0
    let mutable found = 0

    let rec visit (v: int) =
        index[v] <- next
        low[v] <- next
        next <- next + 1
        pending.Push v

        for edge in edges[v] do
            let w = edge.Target

            if index[w] < 0 then
                visit w
                low[v] <- min low[v] low[w]
            elif component'[w] < 0 then
                low[v] <- min low[v] index[w]

        if low[v] = index[v] then
            let mutable w = -1

            while w <> v do
                w <- pending.Pop()
                component'[w] <- found

            found <- found + 1

    for v in 0 .. count - 1 do
        if index[v] < 0 then
            visit v

    component'

/// the edges of a shortest way from `source` to `goal`, each with the type it leaves
let private path (edges: Edge list[]) (source: int) (goal: int) : (int * Edge) list =
    let reached = Dictionary<int, int * Edge>()
    let next = Queue<int>()
    next.Enqueue source

    while next.Count > 0 && source <> goal && not (reached.ContainsKey goal) do
        let v = next.Dequeue()

        for edge in edges[v] do
            if edge.Target <> source && reached.TryAdd(edge.Target, (v, edge)) then
                next.Enqueue edge.Target

    let rec back (v: int) found =
        if v = source then
            found
        else
            let from, edge = reached[v]
            back from ((from, edge) :: found)

    back goal []

let digits (text: string) =
    text <> "" && Seq.forall Char.IsAsciiDigit text

/// without the numbers that tell instances apart: `name_12_3` is `name`
let rec unnumbered (name: string) =
    let at = name.LastIndexOf '_'

    if at > 0 && digits (name.Substring(at + 1)) then
        unnumbered (name.Substring(0, at))
    else
        name

/// `List`1_op_ColonColon_6` as `List.Cons`, the values a function keeps as `closure`
let readable (name: string) =
    let parts = (unnumbered name).Replace("op_ColonColon", "Cons").Replace("op_Nil", "Nil").Split '`'

    // after a backquote come the number of type parameters and, for a case of a union, its name
    let after (part: string) =
        let rest = part.TrimStart("0123456789".ToCharArray())
        if rest.StartsWith "_" then "." + rest.Substring 1 else rest

    match parts[0] + String.concat "" (Seq.map after (Seq.skip 1 parts)) with
    | "env" -> "closure"
    | name -> name

/// `Tree_Node`, a case of a union, as `Tree.Node`
let typeName (types: WTypeDeclEntry[]) (index: int) =
    let name = readable types[index].Name

    match types[index].Def with
    | WTypeDef.Struct(_, Some parent) when name.StartsWith(readable types[parent].Name + "_") ->
        let union = readable types[parent].Name
        $"{union}.{name.Substring(union.Length + 1)}"
    | _ -> name

/// a field or an element of it: `Cache.Last`, `Option.Some(0)`, `array[]`
let fieldName (types: WTypeDeclEntry[]) (index: int) (field: string) =
    let name = typeName types index

    match field with
    | "[]" -> $"{name}[]"
    | field when field.StartsWith "_" && digits (field.Substring 1) -> $"{name}({field.Substring 1})"
    | field -> $"{name}.{field}"

type Analysis =
    {
        /// `Candidate[i]`: a value of exactly the type `i` can be part of a cycle
        Candidate: bool[]
        /// for each group of types that reach each other, one way round: why the program pays for them
        Reasons: string list
        /// the way round the group of a candidate type
        Round: int -> string option
    }

/// `keeps` says of a field that nothing writes it once its value is visible
let analyse (types: WTypeDeclEntry list) (keeps: int * int -> bool) : Analysis =
    let entries = Array.ofList types
    let defs = [| for t in entries -> t.Def |]
    let count = defs.Length

    /// each struct type under those it extends
    let subtypes =
        let below = Array.init count (fun i -> List<int>([ i ]))

        let rec ancestors (i: int) =
            match defs[i] with
            | WTypeDef.Struct(_, Some parent) -> parent :: ancestors parent
            | _ -> []

        for i in 0 .. count - 1 do
            for a in ancestors i do
                below[a].Add i

        below

    let objects = [ for i in 0 .. count - 1 do if not defs[i].IsFunc then i ]

    /// what a value of the type can refer to
    let targets (ty: WType) =
        match ty with
        | WType.Ref(i, _) when not defs[i].IsFunc -> List.ofSeq subtypes[i]
        | WType.EqRef
        | WType.AnyRef -> objects
        | _ -> []

    let edges =
        Array.init count (fun i ->
            match defs[i] with
            | WTypeDef.Struct(fields, _) ->
                [ for f, field in List.indexed fields do
                      for target in targets field.Type ->
                          { Target = target
                            Field = field.Name
                            Written = not (keeps (i, f)) } ]
            | WTypeDef.Array(element, _) ->
                [ for target in targets element ->
                      { Target = target
                        Field = "[]"
                        Written = true } ]
            | WTypeDef.Func _ -> [])

    let component' = components count edges

    /// the edges that stay inside a component
    let within =
        Array.init count (fun i -> edges[i] |> List.filter (fun e -> component'[e.Target] = component'[i]))

    /// for each component that can close a cycle, the first written edge inside it
    let closing =
        [ for i in 0 .. count - 1 do
              for edge in within[i] do
                  if edge.Written then
                      i, edge ]
        |> List.distinctBy (fun (i, _) -> component'[i])

    let cyclic = HashSet<int> [ for i, _ in closing -> component'[i] ]

    let step (from: int, edge: Edge) = fieldName entries from edge.Field

    let rounds =
        [ for i, edge in closing ->
              let round = (i, edge) :: path within edge.Target i
              component'[i], String.concat " -> " [ yield! List.map step round; yield typeName entries i ] ]

    let byComponent = dict rounds

    {
        Candidate = Array.init count (fun i -> cyclic.Contains component'[i])
        Reasons = List.map snd rounds
        Round =
            fun i ->
                match byComponent.TryGetValue component'[i] with
                | true, round -> Some round
                | _ -> None
    }
