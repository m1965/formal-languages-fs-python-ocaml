(* Larkita for OCaml: a parser generator for canonical LR(1) parsers that return abstract syntax trees.

   This is a port of the Python package Larkita by Karl Stroetmann
   (https://github.com/karlstroetmann/Larkita).  A grammar is written in Lark's EBNF notation and
   contains nothing but the grammar: no semantic actions, no token declarations, and no separate
   scanner specification.  The abstract syntax tree follows from the grammar:

     expr: expr "+" product              ("+", ast(expr), ast(product))
     stmnt: IDENTIFIER ":=" expr ";"     ((":=", ";"), ("IDENTIFIER", name), ast(expr))
     factor: "(" expr ")" %ignore "(", ")"   ast(expr)
     atom: NUMBER                        ("NUMBER", text)
     program: statement*                 ("program", ast(s1), ..., ast(sn))

   The trees are values of the type nested of nested.ml, e.g. ("+", l, r) is Node [Leaf (Str "+"); l; r].
   nested.ml has to be loaded first: nb.ml does this.  Load Larkita with  load_lib "larkita.ml"
   (or #use "nested.ml" and then this file after #use "topfind").  Then

     let parser = Larkita.open_ "calc.lark"        (* writes calc.out *)
     let ast = Larkita.parse parser "x := 1 + 2;"

   Every statement of a grammar ends with a semicolon.  Shift/reduce conflicts can be resolved with
   the precedence declarations %left, %right, %nonassoc, %precedence, and %prec, as in bison.

   Every time a parser is generated, the file <grammar>.out describes the LR(1) automaton: the rules
   with the abstract syntax trees they build, the precedences, the conflicts, and all states with
   their lookaheads.  This is the port of version 0.8.0 of Larkita. *)

#directory "+compiler-libs";;

let larkita_dir =
  let d = Filename.dirname __FILE__ in
  if Filename.is_relative d then Filename.concat (Sys.getcwd ()) d else d

let () =
  List.iter
    (fun file ->
      let path = Filename.concat larkita_dir file in
      if not (Toploop.use_silently Format.err_formatter (Toploop.File path)) then failwith ("could not load " ^ path))
    [ "larkita_base.ml"; "larkita_regex.ml"; "larkita_lexer.ml"; "larkita_lr.ml"; "larkita_report.ml"; "larkita_grammar.ml" ]
;;

let () = Larkita_grammar.grammars_dir := Filename.concat larkita_dir "grammars"

type token = Larkita_base.token = {
  type_ : string;
  value : string;
  start_pos : int;
  line : int;
  column : int;
  end_line : int;
  end_column : int;
  end_pos : int;
  byte_pos : int;
}

module Larkita = struct
  include Larkita_base
  open Larkita_lexer
  open Larkita_lr

  type lexer_kind = [ `Contextual | `Basic ]

  type t = {
    source_path : string option;
    out_file : string option;
    start : string;
    terminals : terminal_def list;
    literals : (string * string) list;
    rules : rule list;
    ignore_tokens : string list;
    conflicts : conflict list;
    analyzer : analyzer;
    conf : lexer_conf;
    lexer : lexer_kind;
    run : string -> ast;
    run_tokens : token list -> ast;
    basic : basic_lexer Lazy.t;
  }

  let callbacks_of (a : analyzer) =
    let aux = aux_names (List.tl (Array.to_list a.rules)) in
    Array.mapi (fun i r -> if i = 0 then (fun _ -> failwith "root") else make_callback r aux) a.rules

  let result_of (v : value) : ast =
    match v with
    | Ast t -> t
    | Kids _ | Token _ -> failwith "Larkita: the start rule did not return an abstract syntax tree"

  let make_parser (a : analyzer) (conf : lexer_conf) (lexer : lexer_kind) : string -> ast =
    let table = parse_table a in
    let callbacks = callbacks_of a in
    let next_token =
      match lexer with
      | `Basic ->
          let lx = basic_lexer conf in
          fun st state -> next_token lx st (Some state)
      | `Contextual ->
          let cl = contextual_lexer conf (accepted_symbols a) in
          fun st state -> contextual_next_token cl st state
    in
    fun text ->
      let st = lexer_state text in
      result_of
        (Larkita_lr.parse table a.rules callbacks (fun t -> Token t) (next_token st) (format_expected conf.terminals_by_name))

  (* parses tokens that come from another scanner, bypassing the lexer *)
  let make_token_parser (a : analyzer) (conf : lexer_conf) : token list -> ast =
    let table = parse_table a in
    let callbacks = callbacks_of a in
    fun tokens ->
      let rest = ref tokens in
      let next _ = match !rest with [] -> None | t :: r -> rest := r; Some t in
      result_of (Larkita_lr.parse table a.rules callbacks (fun t -> Token t) next (format_expected conf.terminals_by_name))

  (* maps the string literals that occur in the rules to the names of their terminals, sorted by literal *)
  let literals_of (rules : rule list) (terminals : terminal_def list) : (string * string) list =
    let literals = ref [] in
    List.iter
      (fun (rule : rule) ->
        List.iter
          (fun (sym : symbol) ->
            if sym.is_term && (sym.filter_out || sym.text <> None) then
              match List.find_opt (fun (t : terminal_def) -> t.name = sym.name) terminals with
              | Some t when t.pattern.is_str ->
                  literals := (t.pattern.value, sym.name) :: List.remove_assoc t.pattern.value !literals
              | _ -> ())
          rule.expansion)
      rules;
    List.sort compare !literals

  (* create grammar: generates a parser for the grammar (a string).
     - start: the start symbol, by default the first rule of the grammar.
     - lexer: `Contextual (the default) only matches the terminals that the parser can accept in
       its current state; `Basic always matches all terminals.
     - import_paths: additional directories for %import.
     - source_path: the file name of the grammar, used for relative imports and to name the output file.
     - out_file: the output file; by default source_path with the extension .out, or grammar.out.
     - write_out_file: false writes no output file (out_file=False in Python).
     - g_regex_flags: flags applied to all terminals, e.g. "i".
     - merge_states: merge states with the same core, as long as this is safe.
     Raises Grammar_error if the grammar is wrong or has unresolved reduce/reduce conflicts (the
     output file is written anyway).  Shift/reduce conflicts are resolved by the precedence
     declarations as in bison; the remaining ones are resolved in favour of shift and reported with
     a warning (see conflict_warnings). *)
  let create ?start ?(lexer : lexer_kind = `Contextual) ?(import_paths = []) ?source_path ?out_file
      ?(write_out_file = true) ?(g_regex_flags = "") ?(merge_states = false) (grammar : string) : t =
    let source = Option.value source_path ~default:"<string>" in
    let g = Larkita_grammar.load_grammar grammar source import_paths in
    let start =
      match (start, g.first_rule) with
      | Some s, _ | None, Some s -> s
      | None, None -> raise (Grammar_error "The grammar does not contain any rules")
    in
    let terminals, rules, ignore_tokens, precedence = Larkita_grammar.compile_grammar g [ start ] in
    let literals = literals_of rules terminals in
    let out_file =
      if not write_out_file then None
      else
        match (out_file, source_path) with
        | Some f, _ -> Some f
        | None, Some p -> Some (Filename.remove_extension p ^ ".out")
        | None, None -> Some "grammar.out"
    in
    let conf = lexer_conf ~g_regex_flags terminals ignore_tokens in
    let collision = if lexer = `Contextual then Some (token_collisions conf) else None in
    let a = Larkita_lr.build ~merge_states ?collision ~precedence rules start in
    let terminal_names = Hashtbl.create 32 in
    List.iter (fun (t : terminal_def) -> Hashtbl.replace terminal_names t.name (user_repr t)) terminals;
    a.conflicts <-
      List.map
        (fun c -> { c with c_terminal_repr = Option.value (Hashtbl.find_opt terminal_names c.c_terminal) ~default:c.c_terminal })
        a.conflicts;
    let see =
      match out_file with
      | Some f -> Larkita_report.write_report f a terminal_names source; ", see " ^ f
      | None -> ""
    in
    let unresolved = List.filter (fun c -> not c.resolved) a.conflicts in
    if unresolved <> [] then
      raise
        (Grammar_error
           (Printf.sprintf "The grammar has %d unresolved reduce/reduce conflict(s)%s:\n%s" (List.length unresolved) see
              (String.concat "\n" (List.map (fun c -> Printf.sprintf "  * state %d on %s" c.c_state c.c_terminal_repr) unresolved))));
    let shift_reduce = List.filter (fun (c : conflict) -> c.shift_state <> None && c.precedence = None) a.conflicts in
    if shift_reduce <> [] then
      warn_conflict (Printf.sprintf "%d shift/reduce conflict(s) were resolved as shift%s" (List.length shift_reduce) see);
    {
      source_path; out_file; start; terminals; literals; rules; ignore_tokens; conflicts = a.conflicts; analyzer = a; conf;
      lexer; run = make_parser a conf lexer; run_tokens = make_token_parser a conf; basic = lazy (basic_lexer conf);
    }

  (* open_ file_name: reads the grammar from a file (Larkita.open of Python) *)
  let open_ ?rel_to ?start ?lexer ?import_paths ?out_file ?write_out_file ?g_regex_flags ?merge_states (file_name : string) : t =
    let file_name =
      match rel_to with
      | Some r -> Filename.concat (Filename.dirname r) file_name
      | None -> file_name
    in
    let text = In_channel.with_open_bin file_name In_channel.input_all in
    create ?start ?lexer ?import_paths ~source_path:file_name ?out_file ?write_out_file ?g_regex_flags ?merge_states text

  (* to_nested t converts the internal tree t into a nested tuple:
       Node ([h], cs)   ->  (h, c1, ..., cn)
       Node (hs, cs)    ->  ((h1, ..., hk), c1, ..., cn)
       Tok (n, text)    ->  (n, text)
       Lit s            ->  s *)
  let rec to_nested (t : ast) : nested =
    let str (s : string) : nested = Leaf (Str s) in
    match t with
    | Lit s -> str s
    | Tok (name, text) -> (Node [ str name; str text ] : nested)
    | Node ([ h ], children) -> (Node (str h :: List.map to_nested children) : nested)
    | Node (hs, children) -> (Node ((Node (List.map str hs) : nested) :: List.map to_nested children) : nested)

  (* parse parser text: the abstract syntax tree of text.  Raises Unexpected_input on a syntax error. *)
  let parse (p : t) (text : string) : nested = to_nested (p.run text)

  (* parse_tokens parser tokens: parses tokens that come from another scanner and returns the abstract
     syntax tree.  The type of a token is the name of a terminal; literals gives the names of the
     terminals of the string literals.  Raises Unexpected_input if the parser cannot accept a token. *)
  let parse_tokens (p : t) (tokens : token list) : nested = to_nested (p.run_tokens tokens)

  (* token type_ value: a token for parse_tokens, e.g. token "NUMBER" "42" *)
  let token ?(line = 1) ?(column = 1) (type_ : string) (value : string) : token =
    { type_; value; start_pos = 0; line; column; end_line = line; end_column = column; end_pos = 0; byte_pos = 0 }

  (* lex parser text: the tokens of the text, produced by a basic lexer; ignored tokens are skipped *)
  let lex (p : t) (text : string) : token list = List.of_seq (lex_all (Lazy.force p.basic) text)

  (* to_string t: the tree t with strings in single quotes, the format of the test data in
     tests/larkita_expected.json *)
  let to_string (t : nested) : string = Nested.to_string ~quote:py_repr t

  (* the parse table (parse_table of Python): Array.length (parse_table p).table is the number of states *)
  let parse_table (p : t) : Larkita_lr.parse_table = Larkita_lr.parse_table p.analyzer

  let conflicts (p : t) : conflict list = p.conflicts
  let literals (p : t) : (string * string) list = p.literals

  (* a conflict as Python shows it, e.g. <shift/reduce conflict in state 5 on "+"> *)
  let conflict_to_string (c : conflict) : string =
    Printf.sprintf "<%s conflict in state %d on %s>" (conflict_kind c) c.c_state c.c_terminal_repr
  let rules (p : t) : rule list = p.rules
  let terminals (p : t) : terminal_def list = p.terminals

  (* with_conflict_warnings mode f calls f with the given treatment of conflict warnings, like
     "with warnings.catch_warnings(): warnings.simplefilter('error', ConflictWarning)" in Python
     for mode = `Raise *)
  let with_conflict_warnings (mode : [ `Print | `Raise | `Ignore ]) (f : unit -> 'a) : 'a =
    let saved = !conflict_warnings in
    conflict_warnings := mode;
    Fun.protect ~finally:(fun () -> conflict_warnings := saved) f
  let out_file (p : t) = p.out_file
  let start (p : t) = p.start

  (* the text of the output file *)
  let report (p : t) : string =
    match p.out_file with
    | Some f -> In_channel.with_open_bin f In_channel.input_all
    | None -> invalid_arg "Larkita.report: no output file has been written"

  (* pretty_format t and pretty_print t: the tree t in tuple notation, split into several lines if it is too long *)
  let pretty_format ?width (t : nested) : string = Nested.pretty_format ?width t
  let pretty_print ?width (t : nested) : unit = Nested.pretty_print ?width t

  (* the message of an exception like Python's str(e) *)
  let message (e : unexpected_input) : string = e.message
end

let () =
  Printexc.register_printer (function
    | Larkita.Unexpected_input e -> Some ("Unexpected_input: " ^ e.message)
    | Larkita.Grammar_error m -> Some ("Grammar_error: " ^ m)
    | Larkita.Conflict_warning m -> Some ("Conflict_warning: " ^ m)
    | Larkita.Lex_error m -> Some ("Lex_error: " ^ m)
    | _ -> None)

(* A parser is shown with its grammar file and its start symbol, e.g. <parser "calc.lark", start "stmnt"> *)
let pp_larkita_parser ppf (p : Larkita.t) =
  Format.fprintf ppf "<parser %s, start %s>"
    (Nested.quote (Option.value p.source_path ~default:"<string>")) (Nested.quote p.start);;

#install_printer pp_larkita_parser;;

(* A conflict is shown as in Python, e.g. <shift/reduce conflict in state 5 on "+"> *)
let pp_larkita_conflict ppf (c : Larkita_lr.conflict) = Format.pp_print_string ppf (Larkita.conflict_to_string c);;

#install_printer pp_larkita_conflict;;

(* An uncaught syntax error shows the message of Python's exception, e.g.
   Exception: Larkita_base.Unexpected_input
   Unexpected token Token('ID', 'f') at line 1, column 10. ... *)
let pp_larkita_unexpected ppf (e : Larkita.unexpected_input) = Format.fprintf ppf "@\n%s" e.message;;

#install_printer pp_larkita_unexpected;;
