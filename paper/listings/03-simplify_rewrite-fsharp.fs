let rec matchPattern (pattern: RegExp) (term: RegExp) (substitution: Substitution) : Substitution option =
    match pattern, term with
    | Leaf (Str name), _ when isVariable pattern ->
        match Map.tryFind name substitution with
        | Some previous when previous = term -> Some substitution
        | Some _ -> None
        | None -> Some (Map.add name term substitution)
    | Leaf p, Leaf t when p = t -> Some substitution
    | Node patterns, Node terms when List.length patterns = List.length terms ->
        List.fold2 (fun result p t -> result |> Option.bind (matchPattern p t)) (Some substitution) patterns terms
    | _ -> None

let getRules () : Rule list =
    [ "R+∅", "R"
      "∅+R", "R"
      "R+R", "R"
      "𝜀+R*", "R*"
      // ...
      "(RS*)(𝜀+S)", "RS*" ]
    |> List.map (fun (left, right) -> parse left, parse right)
