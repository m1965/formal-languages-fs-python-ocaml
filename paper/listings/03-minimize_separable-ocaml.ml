let arb (m : 's FSet.t) : 's =
  FSet.choose m

let separate (pairs : 'q pair FSet.t) (states : 'q FSet.t) (sigma : char FSet.t) (delta : 'q trans_rel_det)
    : 'q pair FSet.t =
  let separable = FSet.to_list pairs |> List.map (fun pair -> (pair, ())) |> Dict.of_list in
  let open FSet in
  let* q1 = states in
  let* q2 = states in
  let* c  = sigma in
  if Dict.mem (Dict.find (q1, c) delta, Dict.find (q2, c) delta) separable then return (q1, q2) else empty

let rec fixpoint ?(eq = ( = )) (f : 'a -> 'a) (x : 'a) : 'a =
  let y = f x in
  if eq y x then x else fixpoint ~eq f y

let all_separable_step (q : 'q FSet.t) (sigma : char FSet.t) (delta : 'q trans_rel_det) (s : 'q pair FSet.t) : 'q pair FSet.t =
  FSet.union s (separate s q sigma delta)

let all_separable (q : 'q FSet.t) (a : 'q FSet.t) (sigma : char FSet.t) (delta : 'q trans_rel_det) : 'q pair FSet.t =
  let separable = FSet.union (cart_prod (FSet.diff q a) a) (cart_prod a (FSet.diff q a)) in
  fixpoint (all_separable_step q sigma delta) separable
