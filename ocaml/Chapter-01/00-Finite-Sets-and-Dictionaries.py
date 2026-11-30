# -*- coding: utf-8 -*-
# ---
# jupyter:
#   jupytext:
#     text_representation:
#       extension: .py
#       format_name: percent
#       format_version: '1.3'
#       jupytext_version: 1.19.6
#   kernelspec:
#     display_name: OCaml default
#     language: OCaml
#     name: ocaml-jupyter
# ---

# %% [markdown]
# # Finite Sets and Dictionaries
#
# Almost every algorithm of this lecture works with *finite sets* and with *finite functions*, i.e. functions
# whose domain is a finite set:
# - the set of words in a text (chapter 3),
# - the set $Q$ of states and the set $A$ of accepting states of a finite state machine, the transition
#   function $\delta$, and the *sets of sets* of states that the subset construction produces (chapters 4 and 5),
# - the sets of grammar symbols, the *First* and *Follow* sets, the sets of items, and the parse tables of the
#   parsers (chapters 9 to 13).
#
# This notebook defines the two modules that all later notebooks use for these objects:
# - `FSet`, whose values of type `'a FSet.t` are finite sets with elements of type `'a`, and
# - `Dict`, whose values of type `('k, 'v) Dict.t` are *dictionaries*, i.e. finite functions that map
#   *keys* of type `'k` to *values* of type `'v`.
#
# Every notebook starts with `#use "../lib/nb.ml";;`.  This line executes the code cells of the present notebook
# via `run_notebook`, so `FSet` and `Dict` are available everywhere.  For this reason, this notebook does *not*
# load `nb.ml` itself: it only uses the standard library of OCaml.  Furthermore, the examples of this notebook are
# expressions that do not define any variables, so that they leave no names behind in the notebooks that load it.

# %% [markdown]
# ## Why Not the Modules `Set` and `Map` of the Standard Library?
#
# The standard library of OCaml already contains sets and dictionaries: the modules `Set` and `Map`.  However,
# these modules are *functors*: before we can use sets of integers, we have to create a module for them, e.g.
# ```
# module IntSet = Set.Make (Int)
# ```
# For sets of strings we need another module `Set.Make (String)`, for sets of sets of integers yet another one
# `Set.Make (IntSet)`, and so on.  This is inconvenient, but there is a more serious problem: the elements of a set can have *any* type.
#
# Therefore, we define our own modules, which are *polymorphic*: there is one type `'a FSet.t` for all element
# types `'a`.  Instead of a comparison function that is passed to a functor, they use OCaml's built-in function
# ```
# compare : 'a -> 'a -> int
# ```
# which compares two values of the same type *structurally*: `compare x y` is negative if `x` is less than `y`,
# zero if `x` and `y` are equal, and positive if `x` is greater than `y`.  For numbers and strings, this is the
# usual order, tuples and lists are compared lexicographically.  The names of the functions are the same as
# in the modules `Set` and `Map`, e.g. `FSet.union` and `Dict.find`.
#
# Both modules are *immutable*: a function like `FSet.add` does not change a set but returns a new one.

# %% [markdown] jp-MarkdownHeadingCollapsed=true
# ## The Interface of `FSet`
#
# We start with the *interface* of the module `FSet`, i.e. with the types of the functions that it offers.  In
# OCaml, an interface is a *module type*, which is introduced with `module type ... = sig ... end`.  For two sets
# $A$ and $B$ and an element $x$, the functions compute the following:
#
# | Function                    | Result                                                    |
# |-----------------------------|-----------------------------------------------------------|
# | `empty`                     | $\{\}$                                                    |
# | `singleton x`               | $\{x\}$                                                   |
# | `of_list [x1; ...; xn]`     | $\{x_1, \cdots, x_n\}$                                    |
# | `to_list a`                 | the elements of $A$ as a list in ascending order          |
# | `is_empty a`                | $A = \{\}$                                                |
# | `cardinal a`                | the number of elements $\textrm{card}(A)$                 |
# | `mem x a`                   | $x \in A$                                                 |
# | `add x a`                   | $A \cup \{x\}$                                            |
# | `remove x a`                | $A \backslash \{x\}$                                      |
# | `union a b`                 | $A \cup B$                                                |
# | `inter a b`                 | $A \cap B$                                                |
# | `diff a b`                  | $A \backslash B$                                          |
# | `subset a b`                | $A \subseteq B$                                           |
# | `map f a`                   | $\{ f(x) \mid x \in A \}$                                 |
# | `filter p a`                | $\{ x \in A \mid p(x) \}$                                 |
# | `exists p a`                | $\exists x \in A: p(x)$                                   |
# | `for_all p a`               | $\forall x \in A: p(x)$                                   |
# | `fold f a init`             | $f(x_n, \cdots f(x_2, f(x_1, \textrm{init})) \cdots)$ where $x_1 < x_2 < \cdots < x_n$ are the elements of $A$ |
# | `iter f a`                  | calls `f x` for every $x \in A$ in ascending order        |
# | `choose a`                  | some element of $A$ (here: the smallest)                  |
# | `to_string show a`          | a string like `"{1, 2, 3}"`, where `show` converts the elements to strings |
# | `pp`                        | the function that the notebooks use to print sets         |
# | `return x`, `let*`          | used for *set comprehensions*, see below                  |
#
# The type of the sets is declared as
# ```
# type 'a t = private 'a list
# ```
# This line reveals that a set is *represented* as a list, but the keyword `private` ensures that this list can
# only be *read*:  outside of the module, a set can be converted into a list with the *coercion* `(s :> 'a list)`,
# but a list can not be used as a set.  The only way to turn a list into a set is the function `of_list`.  This is
# important, since only lists of a certain form represent sets, as we will see next.

# %%
module type FSET = sig
  type 'a t = private 'a list

  val empty     : 'a t
  val singleton : 'a -> 'a t
  val of_list   : 'a list -> 'a t
  val to_list   : 'a t -> 'a list
  val is_empty  : 'a t -> bool
  val cardinal  : 'a t -> int
  val mem       : 'a -> 'a t -> bool
  val add       : 'a -> 'a t -> 'a t
  val remove    : 'a -> 'a t -> 'a t
  val union     : 'a t -> 'a t -> 'a t           (* A ∪ B *)
  val inter     : 'a t -> 'a t -> 'a t           (* A ∩ B *)
  val diff      : 'a t -> 'a t -> 'a t           (* A \ B *)
  val subset    : 'a t -> 'a t -> bool           (* A ⊆ B *)
  val map       : ('a -> 'b) -> 'a t -> 'b t
  val filter    : ('a -> bool) -> 'a t -> 'a t
  val exists    : ('a -> bool) -> 'a t -> bool
  val for_all   : ('a -> bool) -> 'a t -> bool
  val fold      : ('a -> 'b -> 'b) -> 'a t -> 'b -> 'b
  val iter      : ('a -> unit) -> 'a t -> unit
  val choose    : 'a t -> 'a                     (* an arbitrary element, here the smallest *)
  val pp        : (Format.formatter -> 'a -> unit) -> Format.formatter -> 'a t -> unit
  val to_string : ('a -> string) -> 'a t -> string

  (* set comprehensions: { f(x, y) | x ∈ A, y ∈ B, p(x, y) } is written as
       let* x = A in let* y = B in if p x y then return (f x y) else empty *)
  val return    : 'a -> 'a t
  val ( let* )  : 'a t -> ('a -> 'b t) -> 'b t
end

# %% [markdown]
# ## Sets as Sorted Lists
#
# We represent a set as a list that is *strictly increasing* with respect to `compare`, i.e. the list is sorted
# and contains no duplicates.  For example, the set $\{3, 1, 2\}$ is represented by the list `[1; 2; 3]`, but
# neither by `[3; 1; 2]` nor by `[1; 1; 2; 3]`.  This *invariant* has an important consequence: every set has
# *exactly one* representation.  Therefore, two sets are equal if and only if their lists are equal, so the
# built-in functions `(=)` and `compare` work for sets without further ado.  This in turn means that the elements
# of a set can be sets themselves: a set of sets is a sorted list of sorted lists, and `compare` orders these
# lists lexicographically.  Likewise, pairs of sets, dictionaries whose keys are sets, etc. work out of the box.
#
# Every function of the module has to *preserve* the invariant: if its arguments are strictly increasing lists,
# then the sets that it returns have to be strictly increasing lists, too.  Until the end of the section, the
# module is built cell by cell under the name `FSetBase`: every cell defines a new module `FSetBase` that
# `include`s the previous one and adds further functions.  At the end, the module `FSet` is obtained by checking
# `FSetBase` against the interface `FSET`, which hides the representation.  Since `FSetBase` itself is never
# checked against the interface, each of these cells can be executed again, even after `FSet` has been defined.
#
# The first cell defines the simple functions:
# - `of_list l` sorts the list `l` and removes duplicates.  The function `List.sort_uniq compare` does exactly
#   this.
# - `mem x s` checks whether `x` occurs in `s`.  We test with `compare x y = 0` instead of `x = y`, so that
#   all functions of the module use the same notion of equality.  (The two differ only for exotic values: for
#   the floating point value `nan` we have `nan = nan` is `false`, but `compare nan nan` is `0`.)
#
# The function `mem` traverses the list, so it needs time $\mathcal{O}(n)$ for a set with $n$ elements.

# %%
module FSetBase = struct
  type 'a t = 'a list

  let empty : 'a t = []

  let singleton (x : 'a) : 'a t = [ x ]
  let of_list (l : 'a list) : 'a t = List.sort_uniq compare l
  let to_list (s : 'a t) : 'a list = s
  let is_empty (s : 'a t) : bool = s = []
  let cardinal (s : 'a t) : int = List.length s
  let mem (x : 'a) (s : 'a t) : bool = List.exists (fun y -> compare x y = 0) s
end

# %% [markdown]
# Since the representation is not yet hidden, the sets are still shown as lists.  `of_list` sorts and removes the
# duplicates.

# %%
FSetBase.of_list [ 3; 1; 4; 1; 5; 9; 2; 6; 5; 3; 5 ]

# %%
FSetBase.of_list [ "the"; "cat"; "sat"; "on"; "the"; "mat" ]

# %%
FSetBase.mem 4 (FSetBase.of_list [ 3; 1; 4 ]), FSetBase.mem 2 (FSetBase.of_list [ 3; 1; 4 ])

# %% [markdown]
# ### Union
#
# To compute the union of two sorted lists `a` and `b`, we could simply compute `of_list (a @ b)`.  However,
# this would sort the elements again, although `a` and `b` are already sorted.  Instead, we *merge* the two lists,
# just like the procedure *merge* of the sorting algorithm *merge sort*.  We compare the first elements `x` of
# `a` and `y` of `b`:
# - If one of the lists is empty, the union is the other list.
# - If `x < y`, then `x` is the smallest element of the union:  `x` is smaller than every element of `b`, since
#   `y` is the smallest element of `b`.  Hence the result is `x` followed by the union of the rest `a'` of `a` and `b`.
# - If `x > y`, then `y` is the smallest element of the union, and the situation is symmetric.
# - If `x` and `y` are equal, the element is put into the result only once, and both lists continue with their
#   rests.
#
# Every step removes at least one element from one of the lists, so the union of two sets with $m$ and $n$
# elements needs time $\mathcal{O}(m + n)$.  The result is strictly increasing, since every element is
# smaller than all elements of the rests of both lists.
#
# The pattern `[], s | s, []` is an *or-pattern*: it matches if the first list is empty and binds `s` to the
# second, or if the second list is empty and binds `s` to the first.

# %%
module FSetBase = struct
  include FSetBase

  let rec union (a : 'a t) (b : 'a t) : 'a t =
    match a, b with
    | [], s | s, [] -> s
    | x :: a', y :: b' ->
        let c = compare x y in
        if c < 0 then x :: union a' b
        else if c > 0 then y :: union a b'
        else x :: union a' b'
end

# %%
FSetBase.union (FSetBase.of_list [ 1; 3; 5; 7 ]) (FSetBase.of_list [ 2; 3; 4; 7; 8 ])

# %% [markdown]
# ### Intersection and Difference
#
# Intersection and difference work the same way as the union.  Only the cases differ:
# - The intersection `inter a b` keeps an element only if it occurs in *both* lists, i.e. in the case `x = y`.
#   If `x < y`, then `x` does not occur in `b`, since all elements of `b` are at least as large as `y`.
#   Hence `x` is dropped.  The case `x > y` is symmetric.  If one of the lists is empty, so is the intersection.
# - The difference `diff a b` keeps the elements of `a` that do not occur in `b`.  If `x < y`, then `x` does
#   not occur in `b` and is kept.  If `x > y`, the element `y` of `b` is irrelevant for the rest of `a` and is
#   skipped.  If `x = y`, then `x` is removed.  If `b` is empty, there is nothing left to remove.

# %%
module FSetBase = struct
  include FSetBase

  let rec inter (a : 'a t) (b : 'a t) : 'a t =
    match a, b with
    | [], _ | _, [] -> []
    | x :: a', y :: b' ->
        let c = compare x y in
        if c < 0 then inter a' b
        else if c > 0 then inter a b'
        else x :: inter a' b'

  let rec diff (a : 'a t) (b : 'a t) : 'a t =
    match a, b with
    | [], _ -> []
    | s, [] -> s
    | x :: a', y :: b' ->
        let c = compare x y in
        if c < 0 then x :: diff a' b
        else if c > 0 then diff a b'
        else diff a' b'
end

# %%
FSetBase.inter (FSetBase.of_list [ 1; 3; 5; 7 ]) (FSetBase.of_list [ 2; 3; 4; 7; 8 ]),
FSetBase.diff  (FSetBase.of_list [ 1; 3; 5; 7 ]) (FSetBase.of_list [ 2; 3; 4; 7; 8 ])

# %% [markdown]
# ### The Subset Relation
#
# `subset a b` checks whether $A \subseteq B$ holds.  Again, the two lists are traversed simultaneously:
# - The empty set is a subset of every set.
# - A non-empty set is not a subset of the empty set.
# - If `x < y`, then `x` does not occur in `b`, so $A$ is not a subset of $B$.
# - If `x > y`, then `y` is not needed, and we continue with the rest of `b`.
# - If `x = y`, the element `x` is contained in $B$, and we check the rests of both lists.
#
# The notebooks of chapters 4 and 5 use `subset` to find out whether a loop has reached a *fixed point*: a loop
# that adds new elements to a set stops when the newly found elements are a subset of those found already.

# %%
module FSetBase = struct
  include FSetBase

  let rec subset (a : 'a t) (b : 'a t) : bool =
    match a, b with
    | [], _ -> true
    | _, [] -> false
    | x :: a', y :: b' ->
        let c = compare x y in
        if c < 0 then false
        else if c > 0 then subset a b'
        else subset a' b'
end

# %%
FSetBase.subset (FSetBase.of_list [ 3; 7 ]) (FSetBase.of_list [ 2; 3; 4; 7; 8 ]),
FSetBase.subset (FSetBase.of_list [ 3; 5 ]) (FSetBase.of_list [ 2; 3; 4; 7; 8 ])

# %% [markdown]
# ### Further Functions
#
# The remaining functions are short, but each of them has to respect the invariant:
# - `add x s` and `remove x s` are reduced to `union` and `diff`: the list `[x]` is a set with one element.
# - `map f s` applies `f` to every element.  The resulting list need not be strictly increasing: `f` may change
#   the order of the elements, and different elements may have the same image.  Therefore, the result is passed to
#   `of_list`.
# - `filter p s` keeps the elements that satisfy `p`.  A part of a strictly increasing list is still strictly
#   increasing, so `List.filter` can be used directly.  The same holds for `exists`, `for_all`, and `iter`,
#   which do not build new sets at all.
# - `fold f s init` combines the elements in ascending order with the function `f`, starting with `init`.  The
#   order of the arguments of `f` is the same as in the module `Set` of the standard library: first the
#   element, then the value accumulated so far.  `List.fold_left` expects these arguments in the other order,
#   so they are swapped.
# - `choose s` returns the smallest element of `s`.  If `s` is empty, there is no element to return, and the
#   exception `Invalid_argument` is raised.

# %%
module FSetBase = struct
  include FSetBase

  let add (x : 'a) (s : 'a t) : 'a t = union [ x ] s
  let remove (x : 'a) (s : 'a t) : 'a t = diff s [ x ]
  let map (f : 'a -> 'b) (s : 'a t) : 'b t = of_list (List.map f s)
  let filter (p : 'a -> bool) (s : 'a t) : 'a t = List.filter p s
  let exists (p : 'a -> bool) (s : 'a t) : bool = List.exists p s
  let for_all (p : 'a -> bool) (s : 'a t) : bool = List.for_all p s
  let fold (f : 'a -> 'b -> 'b) (s : 'a t) (init : 'b) : 'b = List.fold_left (fun acc x -> f x acc) init s
  let iter (f : 'a -> unit) (s : 'a t) : unit = List.iter f s

  let choose (s : 'a t) : 'a =
    match s with
    | x :: _ -> x
    | [] -> invalid_arg "FSet.choose: empty set"
end

# %% [markdown]
# The function `fun x -> x mod 3` maps the six elements below to only three different values, and the order of
# the images differs from the order of the arguments.

# %%
FSetBase.map (fun x -> x mod 3) (FSetBase.of_list [ 1; 2; 3; 4; 5; 6 ])

# %%
FSetBase.fold (fun x sum -> x + sum) (FSetBase.of_list [ 1; 2; 3; 4 ]) 0

# %% [markdown]
# ### Set Comprehensions
#
# In mathematics, sets are often defined by *set comprehensions*, e.g. the cartesian product of two sets is
# $$ A \times B = \bigl\{ (x, y) \mid x \in A, y \in B \bigr\}. $$
# More generally, a set comprehension has the form $\{ e \mid x_1 \in A_1, \cdots, x_n \in A_n, p \}$, where the
# expression $e$ and the condition $p$ may depend on the variables $x_1, \cdots, x_n$.  OCaml has no syntax for
# set comprehensions, but it allows us to define *binding operators*.  If we define a function with the name
# `( let* )`, then the expression
# ```
# let* x = s in e
# ```
# is an abbreviation for `( let* ) s (fun x -> e)`.  We define `( let* ) s f` as the union of all sets `f x`
# where `x` runs through `s`.  The function `List.concat_map f s` applies `f` to every element of `s` and
# concatenates the resulting lists, and `of_list` turns the result into a set.  Furthermore, `return x` is the
# set $\{x\}$.  Then the set comprehension $\{ e \mid x \in A, y \in B, p \}$ is written as
# ```
# let open FSet in
# let* x = a in
# let* y = b in
# if p then return e else empty
# ```
# For every `x` from `a` and every `y` from `b`, the body yields either the set $\{e\}$ or the empty set, and
# `let*` collects all these sets into one.  The line `let open FSet in` makes the operator `let*` and the
# functions `return` and `empty` of the module `FSet` available without the prefix `FSet.`.  In the examples
# below, the module is still called `FSetBase`, so they start with `let open FSetBase in`.

# %%
module FSetBase = struct
  include FSetBase

  let return (x : 'a) : 'a t = singleton x
  let ( let* ) (s : 'a t) (f : 'a -> 'b t) : 'b t = of_list (List.concat_map f s)
end

# %% [markdown]
# The first example computes $\{1, 2, 3\} \times \{\texttt{"a"}, \texttt{"b"}\}$, the second computes the set
# $\{ (x, y) \mid x \in \{1, \cdots, 4\}, y \in \{1, \cdots, 4\}, x < y \}$.

# %%
let open FSetBase in
let* x = of_list [ 1; 2; 3 ] in
let* y = of_list [ "a"; "b" ] in
return (x, y)

# %%
let open FSetBase in
let* x = of_list [ 1; 2; 3; 4 ] in
let* y = of_list [ 1; 2; 3; 4 ] in
if x < y then return (x, y) else empty

# %% [markdown]
# ### Printing Sets
#
# Sets should be printed in the usual mathematical notation, e.g. as `{1, 2, 3}`.  We provide two functions:
# - `to_string show s` returns such a string; the function `show` converts a single element into a string,
#   e.g. `to_string string_of_int s`.
# - `pp pp_elt ppf s` *prints* the set `s` with the help of the module `Format` of the standard library, which
#   breaks long outputs into several lines in a sensible way.  `ppf` is the *formatter* that the output is
#   written to and `pp_elt` is the function that prints one element.
#
# The format string of `Format.fprintf` contains the following directives:
# - `@[<hov 1>` opens a *box* and `@]` closes it.  Inside a `hov` box, the line is only broken when the next
#   element does not fit any more, and the continuation lines are indented by `1` character, so that they
#   start directly below the first element after the opening brace.
# - `,@ ` is a comma followed by a *break hint*: either a blank or a line break.
# - `%a` prints a value with a function that is given as an additional argument.  Here,
#   `Format.pp_print_list` prints the list of elements, using `pp_sep` to print the separators.
#
# Very large sets would fill the screen, so at most `max_shown` elements are printed.  If there are more, the
# output ends with `…` and the number of elements.

# %%
let max_shown = 60

module FSetBase = struct
  include FSetBase

  let to_string (show : 'a -> string) (s : 'a t) : string =
    "{" ^ String.concat ", " (List.map show s) ^ "}"

  let pp (pp_elt : Format.formatter -> 'a -> unit) (ppf : Format.formatter) (s : 'a t) : unit =
    let shown = List.filteri (fun i _ -> i < max_shown) s in
    Format.fprintf ppf "@[<hov 1>{%a%s}@]"
      (Format.pp_print_list ~pp_sep:(fun ppf () -> Format.fprintf ppf ",@ ") pp_elt)
      shown
      (if List.length s > max_shown then Printf.sprintf ", … (%d elements)" (List.length s) else "")
end

# %%
FSetBase.to_string string_of_int (FSetBase.of_list [ 3; 1; 2 ])

# %% [markdown]
# ### Hiding the Representation
#
# Finally, we define the module `FSet` by checking the module `FSetBase` against the interface `FSET`.  The module
# `FSet` contains exactly the functions of the interface, and its type `'a FSet.t` is `private`.  The module
# `FSetBase` is not changed by this; the following notebooks only use `FSet`.  If the module did not implement the
# interface, e.g. if a function had the wrong type, the compiler would report an error here.
#
# The directive `#install_printer FSet.pp` tells the OCaml toplevel to print every value of type `'a FSet.t`
# with the function `FSet.pp`.  The elements are printed with the printers that the toplevel uses for their own
# types, so sets of sets, sets of pairs, etc. are printed correctly, too.

# %%
module FSet : FSET = FSetBase;;

#install_printer FSet.pp;;

# %% [markdown]
# From now on, sets are printed in set notation.

# %%
FSet.of_list [ 3; 1; 4; 1; 5; 9; 2; 6; 5; 3; 5 ]

# %% [markdown]
# The elements of a set can be sets, too.  Since every set has exactly one representation, the sets
# $\{1, 2\}$ and $\{2, 1, 2\}$ are recognized as equal, and the set below has only two elements.

# %%
FSet.of_list [ FSet.of_list [ 1; 2 ]; FSet.of_list [ 2; 1; 2 ]; FSet.empty ]

# %%
FSet.of_list [ 1; 2 ] = FSet.of_list [ 2; 1; 2 ]

# %% [markdown]
# The type of sets is `private`: a list can not be used as a set, so the next cell is rejected by the type
# checker.  This guarantees that every set satisfies the invariant.

# %% tags=["raises-exception"]
FSet.union [ 1; 2 ] [ 2; 3 ]

# %% [markdown]
# In the other direction, a set can be used as a list with a coercion.

# %%
(FSet.of_list [ 3; 1; 2 ] :> int list)

# %% [markdown]
# The empty set has no element that `choose` could return.

# %% tags=["raises-exception"]
FSet.choose FSet.empty

# %% [markdown]
# Only the first `max_shown` elements of a large set are printed.

# %%
FSet.of_list (List.init 100 (fun i -> i * i))

# %% [markdown]
# ## The Interface of `Dict`
#
# A *dictionary* `d` of type `('k, 'v) Dict.t` stores a finite set of pairs $(k, v)$, called *bindings*, where
# every key $k$ occurs at most once.  Hence a dictionary is a finite function that maps the key $k$ to the value
# $v$.
#
# | Function                  | Result                                                                      |
# |---------------------------|-----------------------------------------------------------------------------|
# | `empty`                   | the dictionary without bindings                                             |
# | `of_list [(k1, v1); ...]` | the dictionary with the given bindings; if a key occurs twice, the later binding wins |
# | `to_list d`               | the bindings of `d`, sorted by their keys                                   |
# | `add k v d`               | `d` with the additional binding $(k, v)$, which replaces a binding of `k` in `d` |
# | `find k d`                | the value of `k` in `d`; raises `Not_found` if `k` has no binding           |
# | `find_opt k d`            | `Some v` if `k` is mapped to `v`, `None` if `k` has no binding              |
# | `get k default d`         | the value of `k`, or `default` if `k` has no binding                        |
# | `mem k d`                 | `true` if `k` has a binding in `d`                                          |
# | `union d1 d2`             | the bindings of `d1` and `d2`; for a key that occurs in both, the binding of `d2` wins |
# | `keys d`                  | the keys of `d` as a sorted list                                            |
# | `cardinal d`              | the number of bindings                                                      |
# | `fold f d init`           | combines the bindings with `f k v acc` in ascending order of the keys       |
# | `iter f d`                | calls `f k v` for every binding in ascending order of the keys              |
# | `equal d1 d2`             | `true` if `d1` and `d2` have the same bindings                              |
# | `pp`                      | the function that the notebooks use to print dictionaries                   |
#
# In contrast to `FSet`, the type `('k, 'v) Dict.t` is completely *abstract*:  the interface does not reveal how
# dictionaries are represented.  The reason is explained in the next section.

# %%
module type DICT = sig
  type ('k, 'v) t

  val empty     : ('k, 'v) t
  val of_list   : ('k * 'v) list -> ('k, 'v) t    (* later bindings win *)
  val to_list   : ('k, 'v) t -> ('k * 'v) list    (* sorted by key *)
  val add       : 'k -> 'v -> ('k, 'v) t -> ('k, 'v) t
  val find      : 'k -> ('k, 'v) t -> 'v          (* raises Not_found *)
  val find_opt  : 'k -> ('k, 'v) t -> 'v option
  val get       : 'k -> 'v -> ('k, 'v) t -> 'v
  val mem       : 'k -> ('k, 'v) t -> bool
  val union     : ('k, 'v) t -> ('k, 'v) t -> ('k, 'v) t    (* the bindings of the second dictionary win *)
  val keys      : ('k, 'v) t -> 'k list
  val cardinal  : ('k, 'v) t -> int
  val fold      : ('k -> 'v -> 'a -> 'a) -> ('k, 'v) t -> 'a -> 'a
  val iter      : ('k -> 'v -> unit) -> ('k, 'v) t -> unit
  val equal     : ('k, 'v) t -> ('k, 'v) t -> bool

  val pp :
    (Format.formatter -> 'k -> unit) ->
    (Format.formatter -> 'v -> unit) ->
    Format.formatter -> ('k, 'v) t -> unit
end

# %% [markdown]
# ## Dictionaries as AVL Trees
#
# Dictionaries are mainly used to *look up* values.  A sorted list of bindings would need time $\mathcal{O}(n)$ for every
# look-up.  Therefore, we represent a dictionary as a *binary search tree*, in which a key can be found in time
# $\mathcal{O}(\log n)$.  A binary search tree is either empty, or it is a node `Node (l, k, v, r, h)` consisting of
# - a left subtree `l`, whose keys are all *smaller* than `k`,
# - the key `k` and its value `v`,
# - a right subtree `r`, whose keys are all *greater* than `k`, and
# - the height `h` of the tree, which is stored in the node so that it need not be recomputed.
#
# A search tree is only fast if it is *balanced*: if the keys $1, 2, \cdots, n$ were inserted into an
# unbalanced tree in ascending order, the tree would degenerate into a list.  We use *AVL trees* (named after their
# inventors Adelson-Velsky and Landis), in which the heights of the left and the right subtree of every node
# differ by at most $1$.  It can be shown that an AVL tree with $n$ nodes has a height of at most
# $1.45 \cdot \log_2(n + 2)$.  The module `Map` of the standard library uses AVL trees, too.
#
# The same dictionary can be represented by *different* AVL trees: the shape of the tree depends on the order in
# which the keys have been inserted.  Therefore, two dictionaries must not be compared with `(=)`, which compares
# the trees, but with `Dict.equal`, which compares the bindings.  To prevent mistakes, the type `Dict.t` is
# abstract.
#
# As before, the module is built cell by cell, this time under the name `DictBase`.  The function `height` returns
# the height of a tree, the function `node` builds a node and computes its height.

# %%
module DictBase = struct
  type ('k, 'v) t =
    | Empty
    | Node of ('k, 'v) t * 'k * 'v * ('k, 'v) t * int

  let height (d : ('k, 'v) t) : int =
    match d with
    | Empty -> 0
    | Node (_, _, _, _, h) -> h

  let node (l : ('k, 'v) t) (k : 'k) (v : 'v) (r : ('k, 'v) t) : ('k, 'v) t =
    Node (l, k, v, r, 1 + max (height l) (height r))
end

# %% [markdown]
# ### Rebalancing
#
# When a binding is added to an AVL tree, the height of one of its subtrees may grow by one, and then the
# heights of the two subtrees may differ by $2$.  The function `balance l k v r` builds a node from the
# AVL trees `l` and `r`, whose heights differ by at most $2$, and restores the balance by a *rotation* if
# necessary.  We consider the case that the left subtree `l = Node (ll, lk, lv, lr, _)` is too high; the other case
# is symmetric.
#
# 1. If the left subtree `ll` of `l` is at least as high as its right subtree `lr`, a *single rotation*
#    makes `lk` the new root:
#    ```
#               k                     lk
#             /   \                 /    \
#           lk     r      ==>     ll      k
#          /  \                         /   \
#        ll    lr                     lr     r
#    ```
# 2. Otherwise, the right subtree `lr = Node (lrl, lrk, lrv, lrr, _)` of `l` is higher than `ll`.  A
#    single rotation would not help, since `lr` would just move from the left side to the right side.  Instead, a
#    *double rotation* makes `lrk` the new root:
#    ```
#               k                         lrk
#             /   \                     /     \
#           lk     r       ==>        lk        k
#          /  \                      /  \     /   \
#        ll   lrk                  ll  lrl  lrr    r
#             /  \
#           lrl  lrr
#    ```
#
# Both rotations preserve the order of the keys: in both trees, the keys of `ll` are smaller than `lk`, the
# keys of `lr` (i.e. of `lrl`, then `lrk`, then `lrr`) lie between `lk` and `k`, and the keys of `r` are greater
# than `k`.  Moreover, it can be checked that the resulting trees are balanced.
#
# The cases `_ -> assert false` can not occur: if `l` is higher than `r` by $2$, then `l` is not empty, and in the
# second case `lr` is higher than `ll`, so `lr` is not empty either.  The type checker can not know this, so these
# cases have to be covered nevertheless.

# %%
module DictBase = struct
  include DictBase

  let balance (l : ('k, 'v) t) (k : 'k) (v : 'v) (r : ('k, 'v) t) : ('k, 'v) t =
    let hl = height l and hr = height r in
    if hl > hr + 1 then
      match l with
      | Node (ll, lk, lv, lr, _) when height ll >= height lr -> node ll lk lv (node lr k v r)
      | Node (ll, lk, lv, Node (lrl, lrk, lrv, lrr, _), _) -> node (node ll lk lv lrl) lrk lrv (node lrr k v r)
      | _ -> assert false
    else if hr > hl + 1 then
      match r with
      | Node (rl, rk, rv, rr, _) when height rr >= height rl -> node (node l k v rl) rk rv rr
      | Node (Node (rll, rlk, rlv, rlr, _), rk, rv, rr, _) -> node (node l k v rll) rlk rlv (node rlr rk rv rr)
      | _ -> assert false
    else node l k v r
end

# %% [markdown]
# ### Adding and Finding Bindings
#
# `add k v d` inserts the binding $(k, v)$ into the search tree `d`:
# - If `d` is empty, the result is a tree consisting of a single node.
# - Otherwise, the key `k` is compared with the key `k'` of the root.  If they are equal, the value of the root
#   is replaced by `v`; the shape of the tree does not change.  If `k` is smaller than `k'`, the binding is added to
#   the left subtree, otherwise to the right subtree.  Since the subtree may have become higher, the node is
#   rebuilt with `balance`.
#
# `find_opt k d` searches the key `k`, going left or right depending on the result of `compare`.  `find`, `get`,
# and `mem` are based on `find_opt`.  All four functions need time $\mathcal{O}(\log n)$, and so does `add`.

# %%
module DictBase = struct
  include DictBase

  let empty : ('k, 'v) t = Empty

  let rec add (k : 'k) (v : 'v) (d : ('k, 'v) t) : ('k, 'v) t =
    match d with
    | Empty -> node Empty k v Empty
    | Node (l, k', v', r, h) ->
        let c = compare k k' in
        if c = 0 then Node (l, k, v, r, h)
        else if c < 0 then balance (add k v l) k' v' r
        else balance l k' v' (add k v r)

  let rec find_opt (k : 'k) (d : ('k, 'v) t) : 'v option =
    match d with
    | Empty -> None
    | Node (l, k', v, r, _) ->
        let c = compare k k' in
        if c = 0 then Some v
        else if c < 0 then find_opt k l
        else find_opt k r

  let find (k : 'k) (d : ('k, 'v) t) : 'v =
    match find_opt k d with
    | Some v -> v
    | None -> raise Not_found

  let get (k : 'k) (default : 'v) (d : ('k, 'v) t) : 'v =
    match find_opt k d with
    | Some v -> v
    | None -> default

  let mem (k : 'k) (d : ('k, 'v) t) : bool = find_opt k d <> None
end

# %% [markdown]
# The tree is still visible.  If the keys $1$, $2$, and $3$ are added in this order, the third insertion makes the
# tree unbalanced, and a single rotation makes $2$ the root.

# %%
DictBase.add 3 "c" (DictBase.add 2 "b" (DictBase.add 1 "a" DictBase.empty))

# %% [markdown]
# Even if $1000$ keys are added in ascending order, the height of the tree is only $10$.

# %%
DictBase.height (List.fold_left (fun d k -> DictBase.add k () d) DictBase.empty (List.init 1000 (fun i -> i)))

# %% [markdown]
# ### Traversing a Dictionary
#
# `fold f d acc` visits the nodes *in order*: first the left subtree, then the root, then the right subtree.
# Hence the keys are visited in ascending order.  The value `acc` accumulates the result: the left subtree is
# folded first, the result is combined with the binding of the root by `f`, and the right subtree continues from
# there.  Most of the remaining functions are defined with `fold`:
# - `to_list d` collects the bindings.  Since `::` adds a binding at the *front* of the list, the list is built in
#   descending order and has to be reversed.
# - `of_list l` adds the bindings of `l` one after the other.  As `add` replaces existing bindings, a later binding
#   of the same key wins.
# - `union d1 d2` adds all bindings of `d2` to `d1`, so the bindings of `d2` win.  Here, `add` is passed as the
#   function `f` of `fold`: its arguments `k`, `v`, and the dictionary built so far are exactly the arguments
#   that `fold` supplies.
# - `equal d1 d2` compares the *sorted lists of bindings*, which do not depend on the shape of the trees.

# %%
module DictBase = struct
  include DictBase

  let rec fold (f : 'k -> 'v -> 'a -> 'a) (d : ('k, 'v) t) (acc : 'a) : 'a =
    match d with
    | Empty -> acc
    | Node (l, k, v, r, _) -> fold f r (f k v (fold f l acc))

  let to_list (d : ('k, 'v) t) : ('k * 'v) list = List.rev (fold (fun k v acc -> (k, v) :: acc) d [])
  let of_list (l : ('k * 'v) list) : ('k, 'v) t = List.fold_left (fun d (k, v) -> add k v d) Empty l
  let union (d1 : ('k, 'v) t) (d2 : ('k, 'v) t) : ('k, 'v) t = fold add d2 d1
  let keys (d : ('k, 'v) t) : 'k list = List.map fst (to_list d)
  let cardinal (d : ('k, 'v) t) : int = fold (fun _ _ n -> n + 1) d 0
  let iter (f : 'k -> 'v -> unit) (d : ('k, 'v) t) : unit = fold (fun k v () -> f k v) d ()
  let equal (d1 : ('k, 'v) t) (d2 : ('k, 'v) t) : bool = to_list d1 = to_list d2
end

# %% [markdown]
# ### Printing Dictionaries
#
# A dictionary is printed as the set of its bindings, where a binding $(k, v)$ is written as $k \mapsto v$, e.g.
# `{(0, 'a') ↦ 1, (0, 'b') ↦ 0}`.  The printer works like `FSet.pp`: `pp_binding` prints a single binding in a
# box of its own, so that a line break inside a binding is only made after the arrow.  Again, at most `max_shown`
# bindings are printed.

# %%
module DictBase = struct
  include DictBase

  let pp (pp_key : Format.formatter -> 'k -> unit) (pp_val : Format.formatter -> 'v -> unit)
      (ppf : Format.formatter) (d : ('k, 'v) t) : unit =
    let pp_binding ppf (k, v) = Format.fprintf ppf "@[%a ↦@ %a@]" pp_key k pp_val v in
    let l = to_list d in
    Format.fprintf ppf "@[<hov 1>{%a%s}@]"
      (Format.pp_print_list ~pp_sep:(fun ppf () -> Format.fprintf ppf ",@ ") pp_binding)
      (List.filteri (fun i _ -> i < max_shown) l)
      (if List.length l > max_shown then Printf.sprintf ", … (%d entries)" (List.length l) else "")
end

# %% [markdown]
# ### Hiding the Representation
#
# As for `FSet`, we obtain the module `Dict` by checking `DictBase` against its interface, and install the printer.
# The type `('k, 'v) Dict.t` is abstract, and the functions `height`, `node`, and `balance` are not part of `Dict`.

# %%
module Dict : DICT = DictBase;;

#install_printer Dict.pp;;

# %% [markdown]
# The following dictionary is the transition function of a deterministic finite state machine with the states
# `0` and `1` over the alphabet $\{\texttt{a}, \texttt{b}\}$.

# %%
Dict.of_list [ ((0, 'a'), 1); ((0, 'b'), 0); ((1, 'a'), 1); ((1, 'b'), 0) ]

# %%
Dict.find (0, 'a') (Dict.of_list [ ((0, 'a'), 1); ((0, 'b'), 0) ])

# %% [markdown]
# If a key has no binding, `find` raises the exception `Not_found`, while `get` returns the default value.

# %% tags=["raises-exception"]
Dict.find (1, 'a') (Dict.of_list [ ((0, 'a'), 1); ((0, 'b'), 0) ])

# %%
Dict.get (1, 'a') (-1) (Dict.of_list [ ((0, 'a'), 1); ((0, 'b'), 0) ])

# %% [markdown]
# The next two dictionaries have the same bindings, but since the keys have been inserted in different orders,
# their trees have different shapes.  Therefore, `(=)` regards them as different, while `Dict.equal` correctly
# regards them as equal.

# %%
let d1 = Dict.of_list [ (1, "a"); (2, "b"); (3, "c"); (4, "d") ]
and d2 = Dict.of_list [ (4, "d"); (3, "c"); (2, "b"); (1, "a") ] in
d1 = d2, Dict.equal d1 d2

# %% [markdown]
# The values of a dictionary can be sets, and both printers work together.  The dictionary below is the
# transition relation of a non-deterministic finite state machine: it maps a state and a character to a *set* of
# states.

# %%
Dict.of_list [ ((0, 'a'), FSet.of_list [ 0; 1 ]); ((1, 'b'), FSet.of_list [ 2 ]) ]

# %%
