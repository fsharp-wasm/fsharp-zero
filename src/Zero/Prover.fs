/// Linear arithmetic over the integers, enough to prove bounds.  A goal is proven when the facts and its negation
/// cannot hold together: the formulas are split into their cases, and each case, a set of linear inequalities, is
/// refuted by Fourier–Motzkin elimination.  What is proven is true; what is not proven may be true all the same.
module internal FSharp.Zero.Wasm.Prover

open System
open Checked

/// `Constant + Σ coefficient · variable`
type Linear =
    {
        Constant: int64
        /// no coefficient is zero
        Terms: Map<int, int64>
    }

type Formula =
    /// the linear term is at most zero
    | Holds of Linear
    | Not of Formula
    | All of Formula list
    | Any of Formula list

let constant (value: int64) = { Constant = value; Terms = Map.empty }

let variable (name: int) =
    {
        Constant = 0L
        Terms = Map.ofList [ name, 1L ]
    }

let scale (factor: int64) (term: Linear) =
    if factor = 0L then
        constant 0L
    else
        {
            Constant = factor * term.Constant
            Terms = Map.map (fun _ c -> factor * c) term.Terms
        }

let add (first: Linear) (second: Linear) =
    {
        Constant = first.Constant + second.Constant
        Terms =
            (first.Terms, second.Terms)
            ||> Map.fold (fun terms name c ->
                match c + (Map.tryFind name terms |> Option.defaultValue 0L) with
                | 0L -> Map.remove name terms
                | sum -> Map.add name sum terms)
    }

let subtract (first: Linear) (second: Linear) = add first (scale -1L second)

let atMost (first: Linear) (second: Linear) = Holds(subtract first second)

let less (first: Linear) (second: Linear) =
    Holds(add (subtract first second) (constant 1L))

let equal (first: Linear) (second: Linear) =
    All [ atMost first second; atMost second first ]

let always = All []
let never = Any []

/// cases of a split, and inequalities of an elimination, beyond which a proof is given up
let private cases = 4096
let private inequalities = 512

let rec private divisor (a: int64) (b: int64) =
    if b = 0L then abs a else divisor b (a % b)

/// the same solutions over the integers with the smallest coefficients, which also rounds the constant
let private tighten (term: Linear) =
    match Map.fold (fun d _ c -> divisor d c) 0L term.Terms with
    | 0L
    | 1L -> term
    | d ->
        // the ceiling of `Constant / d`
        let rounded = term.Constant / d + (if term.Constant % d > 0L then 1L else 0L)

        {
            Constant = rounded
            Terms = Map.map (fun _ c -> c / d) term.Terms
        }

/// no values satisfy all of `terms <= 0`
let rec private contradictory (terms: Linear list) : bool =
    if terms |> List.exists (fun t -> t.Terms.IsEmpty && t.Constant > 0L) then
        true
    else
        let terms = terms |> List.filter (fun t -> not t.Terms.IsEmpty) |> List.distinct

        let signs =
            terms
            |> List.collect (fun t -> [ for KeyValue(name, c) in t.Terms -> name, c > 0L ])

        if signs.IsEmpty then
            false
        else
            // the variable whose elimination makes the fewest new inequalities
            let name, _ =
                signs
                |> List.groupBy fst
                |> List.minBy (fun (_, uses) ->
                    let above = uses |> List.filter snd |> List.length
                    above * (uses.Length - above))

            let coefficient (t: Linear) =
                Map.tryFind name t.Terms |> Option.defaultValue 0L

            let above = terms |> List.filter (fun t -> coefficient t > 0L)
            let below = terms |> List.filter (fun t -> coefficient t < 0L)
            let others = terms |> List.filter (fun t -> coefficient t = 0L)

            others.Length + above.Length * below.Length <= inequalities
            && contradictory (
                others
                @ [
                    for a in above do
                        for b in below -> tighten (add (scale -(coefficient b) a) (scale (coefficient a) b))
                ]
            )

/// Integers that satisfy all of `terms <= 0`: the variables are eliminated as above and then chosen in the opposite
/// order, each between the bounds the ones after it leave, as close to zero as they allow.  None where there are none,
/// or where this way of choosing does not find them
let rec private model (terms: Linear list) : Map<int, int64> option =
    let ground, terms = terms |> List.partition (fun t -> t.Terms.IsEmpty)

    if ground |> List.exists (fun t -> t.Constant > 0L) then
        None
    else
        match terms with
        | [] -> Some Map.empty
        | first :: _ ->
            let name = first.Terms |> Map.toSeq |> Seq.head |> fst

            let coefficient (t: Linear) =
                Map.tryFind name t.Terms |> Option.defaultValue 0L

            let above = terms |> List.filter (fun t -> coefficient t > 0L)
            let below = terms |> List.filter (fun t -> coefficient t < 0L)
            let others = terms |> List.filter (fun t -> coefficient t = 0L)

            if others.Length + above.Length * below.Length > inequalities then
                None
            else
                let combined =
                    [
                        for a in above do
                            for b in below -> tighten (add (scale -(coefficient b) a) (scale (coefficient a) b))
                    ]

                model (others @ combined)
                |> Option.bind (fun chosen ->
                    // what only the dropped inequalities name is free: they hold by the choice of `name`
                    let chosen =
                        (chosen, above @ below)
                        ||> List.fold (fun chosen t ->
                            (chosen, t.Terms)
                            ||> Map.fold (fun chosen other _ ->
                                if other = name || chosen.ContainsKey other then chosen else chosen.Add(other, 0L)))

                    let rest (t: Linear) =
                        t.Terms
                        |> Map.fold (fun sum other c -> if other = name then sum else sum + c * chosen[other]) t.Constant

                    let floorDiv (a: int64) (b: int64) =
                        if a % b <> 0L && (a < 0L) <> (b < 0L) then a / b - 1L else a / b

                    let upper =
                        (Int64.MaxValue, above) ||> List.fold (fun u t -> min u (floorDiv (-(rest t)) (coefficient t)))

                    let lower =
                        (Int64.MinValue, below)
                        ||> List.fold (fun l t -> max l (-(floorDiv (-(rest t)) (-(coefficient t)))))

                    if lower > upper then
                        None
                    else
                        Some(chosen.Add(name, max lower (min 0L upper))))

/// whether `leaf` holds of the inequalities of every way the formulas, each as it is or negated, could hold
let private everyCase (leaf: Linear list -> bool) (formulas: (Formula * bool) list) : bool =
    let mutable budget = cases

    /// `pending` in conjunction with `terms`; the splits wait until every inequality is known
    let rec search (pending: (Formula * bool) list) (splits: (Formula list * bool) list) (terms: Linear list) =
        match pending, splits with
        | (formula, negated) :: rest, _ ->
            match formula with
            | Holds term ->
                let term = if negated then add (scale -1L term) (constant 1L) else term
                search rest splits (tighten term :: terms)
            | Not inner -> search ((inner, not negated) :: rest) splits terms
            | All parts
            | Any parts when
                (match formula with
                 | All _ -> not negated
                 | _ -> negated)
                ->
                search ([ for p in parts -> p, negated ] @ rest) splits terms
            | All parts
            | Any parts -> search rest ((parts, negated) :: splits) terms
        | [], (parts, negated) :: others ->
            contradictory terms
            || parts |> List.forall (fun part -> search [ part, negated ] others terms)
        | [], [] ->
            budget <- budget - 1
            budget >= 0 && leaf terms

    search formulas [] []

let rec variables (formula: Formula) : int list =
    match formula with
    | Holds term -> [ for KeyValue(name, _) in term.Terms -> name ]
    | Not inner -> variables inner
    | All parts
    | Any parts -> List.collect variables parts

/// the facts that are connected to the goal by the variables they share, and those that name none
let private relevant (facts: Formula list) (goal: Formula) =
    let rec grow (known: Set<int>) (chosen: Formula list) (rest: (Formula * int list) list) =
        let touching, others =
            rest
            |> List.partition (fun (_, names) -> names.IsEmpty || names |> List.exists known.Contains)

        if touching.IsEmpty then
            chosen
        else
            let known =
                (known, touching)
                ||> List.fold (fun known (_, names) -> List.fold (fun k n -> Set.add n k) known names)

            grow known (List.map fst touching @ chosen) others

    grow (Set.ofList (variables goal)) [] [ for f in facts -> f, variables f ]

/// whether `goal` follows from `facts`
let proves (facts: Formula list) (goal: Formula) : bool =
    try
        everyCase contradictory ((goal, true) :: [ for f in relevant facts goal -> f, false ])
    with :? OverflowException ->
        false

/// values the facts allow and the goal does not hold for, where some are found: what a failed proof can show
let counterexample (facts: Formula list) (goal: Formula) : Map<int, int64> option =
    let mutable found = None

    try
        everyCase
            (fun terms ->
                found <- model terms
                // a case with values ends the search; one without goes on with the next
                found.IsNone)
            ((goal, true) :: [ for f in relevant facts goal -> f, false ])
        |> ignore

        found
    with :? OverflowException ->
        None
