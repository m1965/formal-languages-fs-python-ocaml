let regexp2nfa (alphabet: Set<char>) (expression: RegExp) : Nfa<int> =
    // State allocation is local to one conversion. No previous run affects its result.
    let mutable stateCount = 0
    let getNewState () =
        stateCount <- stateCount + 1
        stateCount
    let rec toNFA expression =
        match expression with
        | Leaf (Int 0) -> genEmptyNFA alphabet (getNewState ()) (getNewState ())
        | Leaf (Str "𝜀") -> genEpsilonNFA alphabet (getNewState ()) (getNewState ())
        | Leaf (Str c) when c.Length = 1 -> genCharNFA alphabet c[0] (getNewState ()) (getNewState ())
        | Node [ left; Leaf (Str "⋅"); right ] ->
            let first = toNFA left
            let second = toNFA right
            catenate first second
        | Node [ left; Leaf (Str "+"); right ] ->
            let first = toNFA left
            let second = toNFA right
            disjunction (getNewState ()) (getNewState ()) first second
        | Node [ expression; Leaf (Str "*") ] ->
            let fragment = toNFA expression
            kleene (getNewState ()) (getNewState ()) fragment
        | _ -> invalidArg "expression" (sprintf "%A is not a regular expression." expression)
    toNFA expression
