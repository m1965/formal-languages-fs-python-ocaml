(* notebook.ml *)
let loaded_libs : (string, unit) Hashtbl.t = Hashtbl.create 8

(* nb.ml *)
let load_lib (file : string) : unit =
  if not (Hashtbl.mem loaded_libs file) then begin
    ignore (use_lib file);
    Hashtbl.add loaded_libs file ()
  end
