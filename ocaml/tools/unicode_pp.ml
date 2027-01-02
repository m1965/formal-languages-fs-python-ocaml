(* unicode_pp.ml: a preprocessor for OCaml programs that use mathematical symbols and Greek letters (see
   lib/unicode_syntax.ml).

     ocamlc -pp "ocaml tools/unicode_pp.ml" program.ml

   The program is parsed and written in the binary format that the compiler accepts from a preprocessor. *)

#directory "+compiler-libs";;
#load "ocamlcommon.cma";;

let () =
  let tool = Sys.argv.(0) in
  let tool = if Filename.is_relative tool then Filename.concat (Sys.getcwd ()) tool else tool in
  let syntax = Filename.concat (Filename.dirname (Filename.dirname tool)) "lib/unicode_syntax.ml" in
  if not (Toploop.use_silently Format.err_formatter (Toploop.File syntax)) then exit 2;
  let file = Sys.argv.(1) in
  let source = In_channel.with_open_bin file In_channel.input_all in
  set_binary_mode_out stdout true;
  if Filename.check_suffix file ".mli" then print_string source
  else begin
    let lexbuf = Lexing.from_string source in
    Location.init lexbuf file;
    Location.input_name := file;
    match Parse.implementation lexbuf with
    | program ->
        print_string Config.ast_impl_magic_number;
        output_value stdout file;
        output_value stdout program
    | exception error ->
        Location.report_exception Format.err_formatter error;
        exit 2
  end
