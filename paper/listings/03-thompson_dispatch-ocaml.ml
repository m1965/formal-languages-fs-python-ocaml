let get_new_state (count : int) : state * int = (count + 1, count + 1)

let rec to_nfa (sigma : char FSet.t) (r : regexp) (count : int) : state nfa * int =
  match r with
  | Leaf (Int 0) -> gen_empty_nfa sigma count
  | Leaf (Str "𝜀") -> gen_epsilon_nfa sigma count
  | Leaf (Str c) -> gen_char_nfa sigma c.[0] count
  | Node [ r1; Leaf (Str "⋅"); r2 ] ->
      let f1, count = to_nfa sigma r1 count in
      let f2, count = to_nfa sigma r2 count in
      (catenate f1 f2, count)
  | Node [ r1; Leaf (Str "+"); r2 ] ->
      let f1, count = to_nfa sigma r1 count in
      let f2, count = to_nfa sigma r2 count in
      disjunction f1 f2 count
  | Node [ r1; Leaf (Str "*") ] ->
      let f, count = to_nfa sigma r1 count in
      kleene f count
  | _ -> invalid_arg "to_nfa: not a regular expression"

let regexp2nfa (sigma : char FSet.t) (r : regexp) : state nfa =
  let f, _ = to_nfa sigma r 0 in
  f
