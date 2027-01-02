(* Mathematical symbols and Greek letters in OCaml programs, loaded by nb.ml.

   The lexer of OCaml reads names like δ or ∪ completely, but then it rejects them because of their characters.  This
   file registers a function with the lexer that is called in this case and returns the right token.  All other tokens
   are passed on unchanged.  Hence a symbol is only a different spelling:  The program is compiled as usual.

   - Greek letters can be used in names like all other letters, e.g. δ, Σ, new_δ, or δ1.
     Names that start with a capital Greek letter are names of variables and functions, too.
   - The symbols below are names of functions and constants, or infix operators.  An infix operator is defined like
     let ( ∪ ) a b = ...; the symbols themselves are defined in unicode.ml or in the notebooks.

   The symbols need not be separated from names by blanks, e.g.  a∪b  is read as  a ∪ b.
   tools/unicode_pp.ml uses this file in order to compile such programs with ocamlc. *)

module Unicode_syntax = struct
  let symbols : (string * Parser.token) list =
    [ (* comparisons, like =  *)
      ("∈", INFIXOP0 "∈"); ("∉", INFIXOP0 "∉"); ("⊆", INFIXOP0 "⊆");
      (* like +  *)
      ("∪", INFIXOP2 "∪"); ("∖", INFIXOP2 "∖");
      (* like *  *)
      ("∩", INFIXOP3 "∩"); ("×", INFIXOP3 "×"); ("∘", INFIXOP3 "∘");
      (* functions and constants *)
      ("∅", LIDENT "∅"); ("⋃", LIDENT "⋃"); ("𝒫", LIDENT "𝒫"); ("∃", LIDENT "∃"); ("∀", LIDENT "∀");
      ("¬", LIDENT "not") ]

  let symbol_at (s : string) (i : int) : (string * Parser.token) option =
    List.find_opt (fun (symbol, _) -> String.starts_with ~prefix:symbol (String.sub s i (String.length s - i))) symbols

  let is_greek (c : Uchar.t) : bool = 0x391 <= Uchar.to_int c && Uchar.to_int c <= 0x3C9

  (* the position behind the name that starts at position i of s *)
  let rec end_of_name (s : string) (i : int) : int =
    if i >= String.length s then i
    else
      match s.[i] with
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' -> end_of_name s (i + 1)
      | _ ->
          let c = String.get_utf_8_uchar s i in
          if is_greek (Uchar.utf_decode_uchar c) then end_of_name s (i + Uchar.utf_decode_length c) else i

  let token (lexer : Lexing.lexbuf -> Parser.token) (lexbuf : Lexing.lexbuf) : Parser.token =
    try lexer lexbuf
    with Lexer.Error _ as error ->
      let text = Lexing.lexeme lexbuf in
      (* the token consists of the first n bytes of text; the lexer continues behind them *)
      let accept (n : int) (token : Parser.token) : Parser.token =
        let rest = String.length text - n in
        lexbuf.lex_curr_pos <- lexbuf.lex_curr_pos - rest;
        lexbuf.lex_curr_p <- { lexbuf.lex_curr_p with pos_cnum = lexbuf.lex_curr_p.pos_cnum - rest };
        token
      in
      if text = "" then raise error
      else
        match symbol_at text 0 with
        | Some (symbol, token) -> accept (String.length symbol) token
        | None -> (
            match end_of_name text 0 with
            | 0 -> raise error
            | n ->
                let name = String.sub text 0 n in
                if n = String.length text && String.for_all (fun c -> c < '\128') name then raise error
                else if String.for_all (fun c -> c < '\128') name then accept n (lexer (Lexing.from_string name))
                else if 'A' <= name.[0] && name.[0] <= 'Z' then accept n (Parser.UIDENT name)
                else if '0' <= name.[0] && name.[0] <= '9' then raise error
                else accept n (Parser.LIDENT name))

  let install () : unit = Lexer.set_preprocessor (fun () -> ()) token

  (* The toplevel writes every name that it does not know as an operator, e.g.  val ( δ ) : int.  This function removes
     the parentheses in such a text, except for the infix operators.  The contents of strings are not changed. *)
  let remove_parentheses (s : string) : string =
    let b = Buffer.create (String.length s) in
    let is_infix (name : string) : bool =
      match List.assoc_opt name symbols with
      | None | Some (LIDENT _) -> false
      | Some _ -> true
    in
    (* the name in parentheses that starts at position i, if it is not an infix operator *)
    let name_at (i : int) : string option =
      if not (String.starts_with ~prefix:"( " (String.sub s i (min 2 (String.length s - i)))) then None
      else
        match String.index_from_opt s i ')' with
        | Some j when j > i + 3 && s.[j - 1] = ' ' ->
            let name = String.sub s (i + 2) (j - i - 3) in
            let is_name = end_of_name name 0 = String.length name || List.mem_assoc name symbols in
            if is_name && String.exists (fun c -> c >= '\128') name && not (is_infix name) then Some name else None
        | _ -> None
    in
    let rec go (i : int) (in_string : bool) : unit =
      if i < String.length s then
        match s.[i] with
        | '\\' when in_string && i + 1 < String.length s ->
            Buffer.add_string b (String.sub s i 2);
            go (i + 2) true
        | '"' ->
            Buffer.add_char b '"';
            go (i + 1) (not in_string)
        | c -> (
            match if in_string then None else name_at i with
            | Some name ->
                Buffer.add_string b name;
                go (i + String.length name + 4) false
            | None ->
                Buffer.add_char b c;
                go (i + 1) in_string)
    in
    go 0 false;
    Buffer.contents b

  (* The phrase is printed into a buffer first.  It must not be printed twice, since the toplevel counts how much of a value it
     has printed already, and replaces the rest by dots. *)
  let install_printer () : unit =
    let print = !Toploop.print_out_phrase in
    Toploop.print_out_phrase :=
      fun ppf phrase ->
        let b = Buffer.create 256 in
        let buffer = Format.formatter_of_buffer b in
        Format.pp_set_geometry buffer ~max_indent:(Format.pp_get_max_indent ppf ()) ~margin:(Format.pp_get_margin ppf ());
        Format.pp_set_max_boxes buffer (Format.pp_get_max_boxes ppf ());
        print buffer phrase;
        Format.pp_print_flush buffer ();
        let text = Buffer.contents b in
        let text = if String.for_all (fun c -> c < '\128') text then text else remove_parentheses text in
        let rec show (lines : string list) : unit =
          match lines with
          | [] | [ "" ] -> Format.pp_print_flush ppf ()
          | [ line ] -> Format.pp_print_string ppf line
          | line :: rest ->
              Format.pp_print_string ppf line;
              Format.pp_force_newline ppf ();
              show rest
        in
        show (String.split_on_char '\n' text)
end

let () = Unicode_syntax.install ()
