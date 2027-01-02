OCaml Versions of the Notebooks of Chapters 1 – 13
=================================================

This directory contains OCaml translations of the Python notebooks in `../Python/Chapter-01` up to
`../Python/Chapter-13`, together with `AST2Dot.ipynb`, which the notebooks of chapters 11 and 13 load.  The notebooks
are up to date with the Python notebooks of Karl Stroetmann's repository as of December 11, 2026 (Larkita 0.10.0,
Pytunia instead of Jasmin).  The notebooks have the same names and the same structure as the Python
notebooks: the markdown cells are taken over and only changed where they talk about Python, and every code
cell is translated into the corresponding OCaml code.  `00-Introduction-to-Python-Type-Annotations.ipynb`
has become `00-Introduction-to-OCaml-Types.ipynb`.  The new notebook
`Chapter-01/00-Finite-Sets-and-Dictionaries.ipynb` defines and explains the modules `FSet` and `Dict`, which all
later notebooks use instead of Python's `set`, `frozenset`, and `dict`.  In
`Chapter-04-05/05-DFA-2-RegExp-Arden.ipynb`, the functions `arden` and `substitute` return a new system of equations
instead of changing the dictionaries `Coeff` and `Const` of the Python version, since `Dict` is immutable.

Like the Python notebooks, the notebooks are stored without outputs.

Setup
-----

The notebooks use the Jupyter kernel [ocaml-jupyter](https://github.com/akabe/ocaml-jupyter) and OCaml 5.

```
brew install opam pcre2 graphviz          # graphviz provides the program dot
opam init
opam install jupyter yojson pcre2 uucp
pip install jupyterlab
ocaml-jupyter-opam-genspec
jupyter kernelspec install --user --name ocaml-jupyter "$(opam var share)/jupyter"
```

Start `jupyter lab` in this directory and select the kernel *OCaml*.

The notebooks load much faster if the libraries are translated once:

```
python3 tools/build_libs.py
```

Run this again after changing a file in `lib` or the notebook `00-Finite-Sets-and-Dictionaries`, or after installing
another version of OCaml.  The result is stored in `lib/_build`, which git ignores.  Without this step, or if a source is
newer than the result, `nb.ml` loads the sources.  This takes about 0.4 seconds per notebook, and 1.6 seconds with Larkita,
instead of about 0.1 seconds.

Checking the Notebooks
----------------------

```
python3 tools/check.py
```

executes all notebooks without a browser and reports every cell that fails.  It works on a copy of the notebooks,
so the notebooks themselves are not changed.  The script calls `jupyter nbconvert`, so the `jupyter` on the `PATH`
needs a working `nbconvert` and the kernel *OCaml*, e.g. the Python environment in which `jupyter lab` is installed.
As the OCaml kernel type checks every cell before it is executed, this is also the type check of the notebooks,
i.e. it replaces `basedpyright`.  Some cells contain type errors on purpose; they are tagged with `raises-exception`.

```
ocaml tests/test_larkita.ml                              # the OCaml port of Larkita, without Python
python3 tools/diff_larkita.py PYTHON SOURCE...           # compares the port with Python's Larkita
```

`tests/test_larkita.ml` checks the port of Larkita against the results that Python's Larkita produces for its own
unit tests.  `tools/diff_larkita.py` needs a Python interpreter `PYTHON` (version 3.12 or newer) with Larkita installed
(`pip install larkita`).  It runs Larkita's unit tests, scripts, or notebooks (`SOURCE`) with a recording wrapper
around the class `Larkita` and replays every call with the OCaml port: the output files, the abstract syntax trees,
the tokens, and the error messages have to be identical.  For example, with a clone of
[Larkita](https://github.com/karlstroetmann/Larkita) in `../../Larkita`:
```
python3 tools/diff_larkita.py python3.13 ../../Larkita ../../Larkita/tutorial/examples/*.py ../python/Chapter-1*/*.ipynb
```

The Directory `lib`
-------------------

Every notebook starts with `#use "../lib/nb.ml";;`, which loads

| File          | Contents                                                                                  | Replaces                         |
|---------------|-------------------------------------------------------------------------------------------|----------------------------------|
| `notebook.ml` | `display_html`, `display_svg`, `display_text`, `display_vegalite`, `dot_to_svg`, `run_notebook`, `string_literal`, `float_to_string`, `pad_right`, `pad_left`, `find_substring`, `slice_between`, `split_on_string`, `contains_substring`, `cat`, `shell`, `time` | `IPython.display`, `%run`, `repr`, `f'{s:n}'`, `s.index(t)`, `s.split(t)`, `t in s`, `!cmd`, `%%time` |
| `../Chapter-01/00-Finite-Sets-and-Dictionaries.ipynb` | the polymorphic immutable modules `FSet` (sets) and `Dict` (dictionaries), executed with `run_notebook` | `set`, `frozenset`, `dict` |
| `nested.ml`   | the types `value` (`Int`, `Float`, `Str`, `Bool`) and `nested` (`Leaf of value`, `Node of nested list`) of abstract syntax trees, `Nested.to_string`, `Nested.pretty_print`, and the printer that shows trees in tuple notation | nested tuples |
| `unicode_syntax.ml` | an extension of the lexer, so that names may contain Greek letters and mathematical symbols (see below) | names like `δ` and `Σ` |
| `unicode.ml`  | the symbols `∅`, `∈`, `∉`, `⊆`, `∪`, `∩`, `∖`, `∃`, and `∀` for the functions of `FSet`   | `in`, `<=`, `\|`, `&`, `-`, `any`, `all` |

Further files are loaded with `load_lib`:

| File           | Contents                                                       | Replaces              |
|----------------|----------------------------------------------------------------|-----------------------|
| `regex.ml`     | the module `Re`: `findall`, `finditer`, `search`, `fullmatch`, `sub`, ... on top of PCRE2 | `re`     |
| `graphviz.ml`  | the module `Graphviz`: building and rendering directed graphs  | `graphviz`            |
| `html5.ml`     | the table `html5` of named HTML entities, generated by `tools/gen_html5_entities.py` | `html.entities.html5` |
| `larkita.ml`   | the OCaml port of [Larkita](https://github.com/karlstroetmann/Larkita) (see below): `Larkita.open_`, `Larkita.create`, `Larkita.parse`, `Larkita.lex`, `Larkita.pprint`, `Larkita.conflicts`, `Larkita.parse_table`, the exceptions `Unexpected_input`, `Grammar_error`, `Conflict_warning` | `larkita` |
| `parser_generator.ml` | no longer used by the notebooks: `generate_parser` runs `ocamllex` and `menhir`, the module `Parse_tree` describes Lark-style parse trees | `lark`, `ply` |

Apart from these, the notebooks only use the opam packages `uucp` (instead of `unicodedata`), `pcre2`, and
`yojson`.  The assembler notebook of chapter 12 and the compilers of chapter 13 need the assembler
[Pytunia](https://pypi.org/project/pytunia/) (`pip install pytunia`, which provides the command `pytunia`) and `java`, like
the Python version.  The plot of `03-Exam-Evaluation.ipynb` is described in [Vega-Lite](https://vega.github.io/vega-lite/),
which *JupyterLab* displays without any further package (instead of `matplotlib`).

Translation Notes
-----------------

* **Types.**  Like the Python notebooks, every notebook shows the definitions of the types it needs.  In OCaml, a variant
  type or a record type is a *new* type every time it is defined, so the values of one notebook could not be passed
  to the functions of another notebook that defines the same type again.  Therefore, a type that is shared by several
  notebooks is defined only in the notebook where it occurs first:  `label` (`Eps | Sym of char`) and the records
  `'q nfa` and `'q dfa` with the fields `states`, `Σ`, `δ`, `start`, and `accepting` in `01-NFA-2-DFA.ipynb`,
  and the variant `action` (`Shift s | Reduce r | Accept`) in `Parse-Table.ipynb`.  The other notebooks load this
  notebook with `run_notebook` and repeat the definition with a *type equation*, e.g.
  `type nonrec 'q nfa = 'q nfa = { states : 'q FSet.t; ... }`.  Such a definition does not create a new type, and the
  compiler checks that it agrees with the original one.  Regular expressions have the type `regexp = nested` (nested
  tuples with the special values `0` and `"𝜀"`, as in Python); as this is only an abbreviation, it may be defined in
  every notebook.  Types that are only used within one notebook, e.g. token kinds, scanner states, and stack markers,
  are variant types instead of strings.  Hence the compiler checks that every `match` is complete, and none of the
  `# type: ignore` comments of the Python notebooks is needed.
* **Sets.**  `FSet.t` represents a set as a sorted list without duplicates.  Since every set has exactly one
  representation, sets of sets and pairs of sets can be compared with `=` and `compare`, as in Python.  Set
  comprehensions are written with `let*` and `return`, e.g. `let open FSet in let* x = a in let* y = b in return (x, y)`.
* **Mathematical notation.**  OCaml only allows letters of Western European languages in names, so `δ` and `∪` are errors in
  standard OCaml.  `unicode_syntax.ml` extends the lexer of the kernel with the function `Lexer.set_preprocessor` of the
  compiler.  The notebooks use the following symbols:

  | Symbol                 | Meaning                                  | Symbol   | Meaning                                         |
  |------------------------|------------------------------------------|----------|-------------------------------------------------|
  | `∅`                    | `FSet.empty`                             | `∃ p s`  | `FSet.exists p s`                               |
  | `x ∈ s`, `x ∉ s`       | `FSet.mem x s`, `not (FSet.mem x s)`     | `∀ p s`  | `FSet.for_all p s`                              |
  | `a ⊆ b`                | `FSet.subset a b`                        | `¬ b`    | `not b`                                         |
  | `a ∪ b`, `a ∩ b`       | `FSet.union a b`, `FSet.inter a b`       | `⋃ m`    | union of a set of sets (`01-NFA-2-DFA.ipynb`)   |
  | `a ∖ b`                | `FSet.diff a b`                          | `𝒫 m`    | power set (`07-Wolf-Goat-Cabbage.ipynb`)        |
  | `a × b`                | cartesian product (`07-Minimize.ipynb`)  | `r ∘ s`  | composition (`ReflexiveTransitiveClosure.ipynb`) |

  `∩`, `×`, and `∘` bind as strongly as `*`, `∪` and `∖` as strongly as `+`, and `∈`, `∉`, and `⊆` as strongly as `=`.
  Greek letters can be used in all names, e.g. `δ`, `Σ`, or `new_δ`, but not in the names of labelled arguments.  The
  old names, e.g. `FSet.union`, can still be used.  The symbols are only a different spelling, so they do not make the
  programs slower.  Editors and `ocamlformat` do not know them.  To compile such a file without Jupyter, use
  `ocamlc -pp "ocaml tools/unicode_pp.ml"`.
* **Order of the definitions.**  In OCaml, a function can only call functions that have already been defined, while
  the Python notebooks often explain a function first and the functions it calls afterwards.  The OCaml notebooks
  therefore define the functions *bottom up*:  The cells, together with the markdown cells that explain them, are
  ordered such that every function comes after the functions it calls, e.g. in the table generators of chapter 10
  `compute_tables` and `Grammar.make` come last.  Functions that call each other, e.g. the functions of a recursive
  descent parser or `execute` and `evaluate` of an interpreter, are defined together with `let rec ... and ...` in a
  single cell that follows the explanations of all of them.  A function that is defined by an application of `cache`
  can not be part of such a group, so `Simplify.ipynb` uses `memoize` with a hash table of its own for these
  functions.  There are no forward references.
* **Accumulators instead of mutable state.**  Where the Python notebooks change a counter that is stored in an object,
  e.g. the counter of the class `RegExp2NFA` in `03-Regexp-2-NFA.ipynb`, the OCaml notebooks pass the counter as an
  *accumulator*:  `to_nfa sigma r count` returns the *Nfa* together with the new value of the counter, which is passed
  on to the next function that creates states.
  Similarly, lists and dictionaries are not built by loops that update a reference:  The code generators of
  chapter 13 combine the code of the subexpressions with `List.concat_map` and `List.fold_left max`, transition
  functions are built with `Dict.of_list` (e.g. `minimize`, `product_automaton`), and the table generators of chapter
  10 first compute the actions of a state as a list of events (`action_events`) and print them afterwards.
  Lists are taken apart with pattern matching instead of `List.hd`, `List.tl`, and `List.nth`.  References remain
  where the Python notebooks keep global state on purpose (the counter of the labels in chapter 13, the output sink
  of `LaTeX2HTML-Exercise.ipynb`) and in code that only produces side effects (drawing graphs, counting in tests).
  The interpreters of chapter 8 use a hash table and `while`, since assignments and loops of the interpreted
  language are imperative.
* **Errors.**  `invalid_arg` reports a value that a function does not expect, e.g. a nested tuple that is no regular
  expression or statement (a programming error), while `failwith` reports errors in the input, e.g. syntax errors.
* **`%run`.**  `run_notebook "X.ipynb"` executes the code cells of a notebook, but every notebook is loaded at
  most once, since loading it again would create new types that are incompatible with the old ones.
* **Outputs.**  Values are shown in OCaml syntax, e.g. `Star (Char 'a')` instead of `('a', '*')`, strings in
  double quotes, and booleans as `true` and `false`.  Apart from that, the outputs of chapters 1 – 3 are the
  same as those of the Python notebooks.  In chapters 4 and 5, the sets of OCaml are sorted while the sets of
  Python are ordered by hash values.  Therefore, the names `S0`, `S1`, ... of the states of a *Dfa* and the
  regular expressions computed by `dfa_2_regexp` (and hence the sizes in `11-Intersection.ipynb` and
  `12-Complement.ipynb`) may differ from the Python version; all results are checked to be correct.
  `Test-Simplify.ipynb` uses OCaml's random number generator, so its random expressions differ, too.  The table
  generators of chapter 10 sort the sets they iterate over, like the Python version, so their outputs (states,
  action tables, goto tables, and the files `parse-table.ml`) agree with the Python version line by line.
* **Fixed-point iterations.**  Like the Python notebooks, every notebook that computes a fixed point defines the
  function `fixpoint` itself:
  `let rec fixpoint ?(eq = ( = )) f x = let y = f x in if eq y x then x else fixpoint ~eq f y`.  Python's
  `fixpoint(f, x, *args)` becomes a partial application:  the function that computes a step takes its additional
  arguments first and the value of the iteration last, e.g. `fixpoint (eps_closure_step delta) (FSet.singleton s)`.  The default
  equality `=` is correct for `FSet.t`, since every set has exactly one representation, but a `Dict.t` is a balanced
  tree whose shape depends on the order of the insertions.  Iterations over dictionaries, e.g. the first and follow
  sets of chapter 10 and the separation table of `07-Minimize-Table.ipynb`, therefore pass `~eq:Dict.equal`.  The
  function `reachable` of chapter 10 uses a hash table and an array that grows while it is traversed, like the Python
  version.  The keys contain the result of `Hashtbl.hash_param`, since the default hash function only looks at the first
  parts of a large key.
* **Searching for grammar rules (chapter 10).**  The LR table generators store the rules of every variable in the field
  `rules_of`, while the Python version searches the list of all rules every time.
* **Stylesheets.**  Like the Python notebooks, the notebooks no longer load `style.css`.  The function `load_css` is
  still contained in `lib/notebook.ml`, but no notebook calls it.
* **Input.**  The OCaml kernel can not read from the keyboard.  The notebooks that need input call
  `simulate_input [...]` with the lines the user is assumed to type; `input` then returns them one by one.
* **Larkita (chapters 7 – 13).**  The Python notebooks use [Larkita](https://github.com/karlstroetmann/Larkita),
  Karl Stroetmann's light-weight version of Lark.  The OCaml notebooks use a port of Larkita to OCaml, which consists
  of the files `lib/larkita*.ml` and reads the same grammar files (`*.lark`, `*.g`) as the Python notebooks.  A grammar
  contains no semantic actions:  the abstract syntax tree follows from the grammar (the string literals of an
  alternative form the *head*, the other symbols the children).  The port generates the same canonical LR(1)
  automaton, the same output file `*.out`, the same abstract syntax trees, the same tokens, and the same error
  messages as Python's Larkita; see `tools/diff_larkita.py`.  The terminals are matched with PCRE2, whose syntax for
  regular expressions is almost the same as Python's.

  `Larkita.parse` returns the nested tuple as a value of the type `nested` of `lib/nested.ml`:  `('+', l, r)` is
  `Node [Leaf (Str "+"); l; r]`, `((':=', ';'), x, e)` is `Node [Node [Leaf (Str ":="); Leaf (Str ";")]; x; e]`,
  `('NUMBER', '42')` is `Node [Leaf (Str "NUMBER"); Leaf (Str "42")]`, and a literal child like `'-'` is
  `Leaf (Str "-")`.  The toplevel prints these values in tuple notation with double quotes, and `Larkita.pretty_print`
  splits long tuples into several lines.  Internally, the port still uses the type `Larkita_base.ast`, since the
  output files depend on it; `Larkita.to_string` writes a tree with single quotes, the format of
  `tests/larkita_expected.json`.  The calculators, the interpreters, the differentiator, and the compilers match on
  the nested tuples like the Python versions.

  `Larkita.open_ "calc.lark"` corresponds to `Larkita.open('calc.lark')`, `~out_file`, `~start`, ``~lexer:`Basic``,
  `~merge_states:true`, and `~write_out_file:false` to the keyword arguments.  `cat "calc.lark"` replaces
  `Code(filename='calc.lark', ...)`.

  The port follows Larkita 0.10.0:  Every rule, terminal definition, and directive of a grammar is terminated by a
  semicolon, and a missing semicolon is reported with the same error message as in Python.  The terminal of a string
  literal is named as the literal is written, including the quotes:  The tokens of `"while"` have the type `"while"`
  and the tokens of `"+"` have the type `"+"`, unless the grammar defines a terminal for this literal, e.g. `PLUS: "+";`.  The precedence
  declarations `%left`, `%right`, `%nonassoc`, `%precedence`, and `%prec` resolve shift/reduce conflicts like Bison
  (`Chapter-11/03-Precedence-Declarations.ipynb`), and the output file contains the precedences and explains how every
  conflict has been resolved.  `Larkita.conflicts p` returns the conflicts of the parser `p` that could not be resolved
  (Python's `p.conflicts`); `Larkita.conflict_to_string` writes a conflict like Python.  Conflicts are still reported by
  a warning on standard error; `Larkita.with_conflict_warnings `Raise f` turns this warning into the exception
  `Conflict_warning`, like `warnings.simplefilter('error', ConflictWarning)`, but the notebooks no longer need it.
  `Larkita.parse_table p` returns the parse table, so `Array.length (Larkita.parse_table p).table` is the number of
  states (Python's `len(p.parse_table.states)`).
* **Abstract syntax trees.**  Every parser of the notebooks returns its abstract syntax tree as a value of the
  type `nested` of `lib/nested.ml`, i.e. as a nested tuple, never as a value of a variant type of its own.  The
  regular expressions of chapter 2 are tuples like `('+', r1, r2)`, those of chapters 4 and 5 are tuples like
  `(r1, '+', r2)` with $\emptyset$ represented by the number `0`, exactly like the Python versions.
* **The notebooks do not mention Python.**  Explanations that compare OCaml with Python belong into this file,
  not into the notebooks.  Every `match` has one case per line.
* **Numbers in interpreted languages.**  `02-Differentiator.ipynb` and the interpreters of chapter 8 reproduce
  Python's arithmetic (`/` returns a float, `%` takes the sign of the divisor, `1 == 1.0`) and print floats like
  Python (`float_to_string`).  OCaml's integers have 63 bits, while Python's are unbounded.
* **`eval`.**  The tests of chapter 6 compare with Python's `eval`; the OCaml version evaluates the expression with
  the OCaml toplevel (`Toploop`).
* **Classes with methods added later** (`EarleyObject`, `ShiftReduceParser`, `Grammar`, ...) become modules that are
  extended cell by cell with `module M = struct include M let f ... end`.
* **Names.**  The names follow the conventions of OCaml, while the structure follows the Python notebooks.  The
  modules keep the names of Stroetmann's classes (`GrammarRule`, `MarkedRule`, `EarleyParser`, ...), but values,
  functions, and record fields are written in snake case:  `parseExpr` becomes `parse_expr`, `actionTable` becomes
  `action_table`, and `regExp2NFA` becomes `regexp2nfa`.  The prefix `m` of Stroetmann's member variables is dropped,
  so `self.mStateNames` becomes `g.state_names`.  There is no `self`:  The first argument of a function of a module
  is named after its role, e.g. `g` for a grammar, `mr` for a marked rule, `emr` for an extended marked rule, `eo`
  for an Earley object, and `ep` for an Earley parser.  The
  helpers of `lib/notebook.ml` do not use the names of Python's functions either:  `string_literal`, `pad_right`,
  `pad_left`, `float_to_string`, and `pretty_print` correspond to `repr`, `str.ljust`, `str.rjust`, `repr` of a
  float, and `pprint`.  Only the module `Re` keeps the names `findall`, `sub`, `search`, ... of the regular
  expression libraries, since the tutorial of chapter 3 is built around these functions.
* **Large outputs.**  The kernel forwards printed text line by line and can lag behind when a cell prints thousands of
  lines.  The table generators of chapter 10 therefore collect their output in a buffer and show it with `display_text`.
  Only the dots that the LR table generators print in order to show their progress are printed directly.
* **Compilers (chapter 13).**  The grammar of the `C` fragment is read from the file `compiler.lark` with
  `Larkita.open_`, like in the Python version.  `Compiler-For.ipynb`, the solution of the former exercise with the loop
  `for (i = a .. b)`, has been removed from the Python version; the OCaml version keeps it, reads its grammar from
  `compiler-for.lark`, and contains the corrections that the Python version of `Compiler.ipynb` has received since then
  (`pop` after expression statements, the stack cell for `System.out` in calls of `println`).  The function `simplify_leaves` simplifies the leaves of the nested tuple returned by Larkita
  like the Python version, and the code generator matches on the nested tuples.  `%cd`, `!cat`, and `!java` become
  `Sys.chdir`, `cat`, and `shell`.  Python's `pytunia.assemble('Primes.jas')` becomes `shell "pytunia Primes.jas"`, which
  runs the command line version of the same assembler; the same holds for `Chapter-12/Assembler.ipynb`.
