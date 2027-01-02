(* The mathematical symbols for the functions of the module FSet, loaded by nb.ml after unicode_syntax.ml.  Every symbol
   is only another name for the function. *)

let ∅ = FSet.empty

let ( ∈ ) = FSet.mem
let ( ∉ ) (x : 'a) (s : 'a FSet.t) : bool = ¬ (FSet.mem x s)
let ( ⊆ ) = FSet.subset

let ( ∪ ) = FSet.union
let ( ∩ ) = FSet.inter
let ( ∖ ) = FSet.diff

let ∃ = FSet.exists
let ∀ = FSet.for_all
