type RegExp = nested

let empty : RegExp = Leaf (Int 0)
let epsilon : RegExp = Leaf (Str "𝜀")
let literal (c: char) : RegExp = Leaf (Str (string c))
let star (r: RegExp) : RegExp = Node [ r; Leaf (Str "*") ]
let concat (r1: RegExp) (r2: RegExp) : RegExp = Node [ r1; Leaf (Str "⋅"); r2 ]
let alt (r1: RegExp) (r2: RegExp) : RegExp = Node [ r1; Leaf (Str "+"); r2 ]
