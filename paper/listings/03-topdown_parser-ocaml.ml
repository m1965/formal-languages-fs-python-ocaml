(* ... *)
and parse_expr_rest (sum : float) (tl : string list) : float * string list =
  match tl with
  | [] -> sum, []
  | "+" :: rl ->
      let product, rest = parse_product rl in
      parse_expr_rest (sum +. product) rest
  | "-" :: rl ->
      let product, rest = parse_product rl in
      parse_expr_rest (sum -. product) rest
  | _ -> sum, tl

(* ... *)
and parse_factor (tl : string list) : float * string list =
  match tl with
  | "(" :: rl -> (
      match parse_expr rl with
      | expr, ")" :: rest -> expr, rest
      | _, rest -> failwith (Printf.sprintf "Parse Error: expected \")\", got %s" (show_tokens rest)))
  | t :: rest -> float_of_string t, rest
  | [] -> failwith "Parse Error: unexpected end of input"
