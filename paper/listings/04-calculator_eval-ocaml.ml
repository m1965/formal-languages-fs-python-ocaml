let rec evaluate_expr (ast : nested) : float =
  match ast with
  | Node [ Leaf (Str "NUMBER"); Leaf (Str value) ] -> float_of_string value
  | Node [ Leaf (Str "IDENTIFIER"); Leaf (Str var_name) ] -> (
      match Dict.find_opt var_name !names2values with
      | Some value -> value
      | None ->
          Printf.printf "Error: variable '%s' is undefined.\n%!" var_name;
          0.0)
  | Node [ Leaf (Str (("+" | "-" | "*" | "/") as op)); left; right ] -> (
      let val_left  = evaluate_expr left  in
      let val_right = evaluate_expr right in
      match op with
      | "+" -> val_left +. val_right
      | "-" -> val_left -. val_right
      | "*" -> val_left *. val_right
      | _   -> val_left /. val_right)
  | _ -> invalid_arg ("Unknown AST structure: " ^ Nested.to_string ast)

let evaluate_ast (ast : nested) : unit =
  match ast with
  | Node [ Node [ Leaf (Str ":="); Leaf (Str ";") ]; Node [ Leaf (Str "IDENTIFIER"); Leaf (Str var_name) ]; expr ] ->
      names2values := Dict.add var_name (evaluate_expr expr) !names2values
  | Node [ Leaf (Str ";"); expr ] -> print_endline (float_to_string (evaluate_expr expr))
  | _ -> invalid_arg ("Unknown AST structure: " ^ Nested.to_string ast)
