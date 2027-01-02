(* Every OCaml notebook starts with

     #use "../lib/nb.ml";;

   This loads the packages the notebooks need and then, without printing their signatures,
   - notebook.ml: display functions and run_notebook (the replacement of %run),
   - ../Chapter-01/00-Finite-Sets-and-Dictionaries.ipynb:
                  the polymorphic modules FSet and Dict (Python's set and dict), executed with run_notebook,
   - nested.ml:   the type nested of abstract syntax trees (nested tuples),
   - unicode_syntax.ml, unicode.ml:
                  mathematical symbols and Greek letters, e.g. a ∪ b instead of FSet.union a b.
   Further files of this directory are loaded with load_lib, e.g.  load_lib "regex.ml".

   tools/build_libs.py translates these files once, so that they need not be translated in every notebook. *)

#use "topfind";;
Topfind.log := ignore;;
(* The kernel already contains the compiler.  Without this line, jupyter.notebook would load it a second time. *)
Topfind.don't_load [ "compiler-libs.common" ];;
#require "jupyter.notebook";;
#require "yojson";;
#require "unix";;
#directory "+compiler-libs";;

let lib_dir = Filename.dirname __FILE__

(* use_lib loads a file of this directory.  It takes the compiled version, if there is one for this version of OCaml
   and if it is newer than all sources, and returns whether it did so. *)
let use_lib : string -> bool =
  let absolute d = if Filename.is_relative d then Filename.concat (Sys.getcwd ()) d else d in
  let sources = absolute lib_dir in
  let build = Filename.concat sources (Filename.concat "_build" Sys.ocaml_version) in
  let time f = (Unix.stat f).Unix.st_mtime in
  let up_to_date =
    match time (Filename.concat build "stamp") with
    | built ->
        Filename.concat sources "../Chapter-01/00-Finite-Sets-and-Dictionaries.ipynb"
        :: (Sys.readdir sources |> Array.to_list |> List.filter (fun f -> String.ends_with ~suffix:".ml" f && f <> "nb.ml") |> List.map (Filename.concat sources))
        |> List.for_all (fun f -> time f <= built)
    | exception Unix.Unix_error _ -> false
  in
  let use path = if not (Toploop.use_silently Format.std_formatter (Toploop.File path)) then failwith ("could not load " ^ path) in
  if up_to_date then begin
    Topdirs.dir_directory build;
    use (Filename.concat build "short_names.ml")
  end;
  fun file ->
    let compiled = Filename.concat build file in
    if up_to_date && Sys.file_exists compiled then (use compiled; true) else (use (Filename.concat sources file); false)

let compiled = use_lib "notebook.ml"

(* Every file is loaded at most once, since loading it again would create new, incompatible
   versions of the types it defines.  The table loaded_libs is defined in notebook.ml. *)
let load_lib (file : string) : unit =
  if not (Hashtbl.mem loaded_libs file) then begin
    ignore (use_lib file);
    Hashtbl.add loaded_libs file ()
  end

(* The modules FSet and Dict are defined in a notebook of chapter 1; its compiled version is called sets.ml. *)
let () =
  let sets = "00-Finite-Sets-and-Dictionaries.ipynb" in
  if compiled then begin
    ignore (use_lib "sets.ml");
    Hashtbl.add loaded_notebooks sets ()
  end
  else run_notebook (Filename.concat lib_dir ("../Chapter-01/" ^ sets))
let () = load_lib "nested.ml"

(* Mathematical symbols like ∪ and ∈, and Greek letters in names.  unicode_syntax.ml has to be loaded before unicode.ml is
   read, since unicode.ml uses the symbols already. *)
let () =
  load_lib "unicode_syntax.ml";
  load_lib "unicode.ml"
let () = Unicode_syntax.install_printer ()
