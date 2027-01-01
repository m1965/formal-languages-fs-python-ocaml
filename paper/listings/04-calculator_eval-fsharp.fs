let rec evaluate names (adt: nested) : float =
    match adt with
    | Node [ Leaf (Str "NUMBER"); Leaf (Str value) ] -> System.Double.Parse(value, System.Globalization.CultureInfo.InvariantCulture)
    | Node [ Leaf (Str "IDENTIFIER"); Leaf (Str name) ] ->
        match Map.tryFind name names with
        | Some value -> value
        | None -> failwithf "Undefined variable: %s" name
    | Node [ Leaf (Str (("+" | "-" | "*" | "/") as op)); left; right ] ->
        let l, r = evaluate names left, evaluate names right
        match op with
        | "+" -> l + r
        | "-" -> l - r
        | "*" -> l * r
        | _ -> divide l r
    | _ -> failwithf "Unknown ADT structure: %s" (toString adt)

let execute names (adt: nested) =
    match adt with
    | Node [ Node [ Leaf (Str ":="); Leaf (Str ";") ]; Node [ Leaf (Str "IDENTIFIER"); Leaf (Str name) ]; expr ] -> Map.add name (evaluate names expr) names, None
    | Node [ Leaf (Str ";"); expr ] -> names, Some(evaluate names expr)
    | _ -> failwithf "Unknown ADT structure: %s" (toString adt)

let calculate names source = execute names (parse parser source)
