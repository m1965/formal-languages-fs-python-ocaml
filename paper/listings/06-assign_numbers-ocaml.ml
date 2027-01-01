let children (t : nested) : nested list =
  match t with
  | Leaf _ -> []
  | Node [] -> []
  | Node (_ :: rest) -> rest

let rec assign_numbers (address : int list) (t : nested) (nodes2numbers : node_map) (n : int) : int =
  Hashtbl.replace nodes2numbers address (string_of_int n);
  let n = ref (n + 1) in
  List.iteri (fun j child -> n := assign_numbers (address @ [ j + 1 ]) child nodes2numbers !n) (children t);
  !n
