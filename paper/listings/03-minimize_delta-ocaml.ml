  let new_delta : 'q trans_rel_set =
    FSet.to_list q
    |> List.concat_map (fun q' ->
           let class_of_q = find_equivalence_class q' equiv_classes in
           FSet.to_list sigma
           |> List.map (fun c -> ((class_of_q, c), find_equivalence_class (Dict.find (q', c) delta) equiv_classes)))
    |> Dict.of_list
  in
  { states = equiv_classes; sigma; delta = new_delta; start = new_q0; accepting = new_accept }
