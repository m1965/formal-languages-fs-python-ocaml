type value =
  | Int of int
  | Float of float
  | Str of string
  | Bool of bool

type nested =
  | Leaf of value
  | Node of nested list

type regexp = nested
