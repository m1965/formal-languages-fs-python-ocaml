/// Preorder addresses distinguish repeated labels without relying on object identity.
let assignNumbers (tree: nested) =
    let rec visit address next tree numbers =
        let numbers = Map.add address next numbers
        children tree
        |> List.indexed
        |> List.fold (fun (counter, known) (index, child) ->
            visit (address @ [index]) counter child known) (next + 1, numbers)
    visit [] 0 tree Map.empty |> snd
