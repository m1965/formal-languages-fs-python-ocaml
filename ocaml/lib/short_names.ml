(* The types of a compiled library x.ml belong to the unit Nb_x, so the toplevel would show the type nested as
   Nb_nested.nested.  This file removes the prefix from everything the toplevel prints, such that the output is the
   same as with the libraries that are loaded from their sources.  It is only loaded by nb.ml together with the
   compiled libraries (see tools/build_libs.py). *)

open Outcometree

let rec ident (id : out_ident) : out_ident =
  match id with
  | Oide_ident { printed_name = s } when String.starts_with ~prefix:"Nb_" s && String.contains s '.' ->
      (* the name of an exception is a single string, e.g. Nb_larkita.Larkita_base.Unexpected_input *)
      let i = String.index s '.' + 1 in
      Oide_ident { printed_name = String.sub s i (String.length s - i) }
  | Oide_dot (Oide_ident { printed_name }, name) when String.starts_with ~prefix:"Nb_" printed_name ->
      Oide_ident { printed_name = name }
  | Oide_dot (i, name) -> Oide_dot (ident i, name)
  | Oide_apply (i, j) -> Oide_apply (ident i, ident j)
  | Oide_ident _ -> id

let rec value (v : out_value) : out_value =
  match v with
  | Oval_array (l, m) -> Oval_array (List.map value l, m)
  | Oval_constr (i, l) -> Oval_constr (ident i, List.map value l)
  | Oval_list l -> Oval_list (List.map value l)
  | Oval_record l -> Oval_record (List.map (fun (i, v) -> (ident i, value v)) l)
  | Oval_tuple l -> Oval_tuple (List.map (fun (n, v) -> (n, value v)) l)
  | Oval_variant (n, v) -> Oval_variant (n, Option.map value v)
  | Oval_lazy v -> Oval_lazy (value v)
  | _ -> v

let rec typ (t : out_type) : out_type =
  match t with
  | Otyp_alias a -> Otyp_alias { a with aliased = typ a.aliased }
  | Otyp_arrow (l, a, b) -> Otyp_arrow (l, typ a, typ b)
  | Otyp_class (i, l) -> Otyp_class (ident i, List.map typ l)
  | Otyp_constr (i, l) -> Otyp_constr (ident i, List.map typ l)
  | Otyp_manifest (a, b) -> Otyp_manifest (typ a, typ b)
  | Otyp_object o -> Otyp_object { o with fields = List.map (fun (n, t) -> (n, typ t)) o.fields }
  | Otyp_record l -> Otyp_record (List.map (fun l -> { l with olab_type = typ l.olab_type }) l)
  | Otyp_sum l -> Otyp_sum (List.map constructor l)
  | Otyp_tuple l -> Otyp_tuple (List.map (fun (n, t) -> (n, typ t)) l)
  | Otyp_variant (Ovar_fields l, b, c) -> Otyp_variant (Ovar_fields (List.map (fun (n, b, l) -> (n, b, List.map typ l)) l), b, c)
  | Otyp_variant (Ovar_typ t, b, c) -> Otyp_variant (Ovar_typ (typ t), b, c)
  | Otyp_poly (l, t) -> Otyp_poly (l, typ t)
  | Otyp_module p -> Otyp_module { opack_path = ident p.opack_path; opack_cstrs = List.map (fun (n, t) -> (n, typ t)) p.opack_cstrs }
  | Otyp_attribute (t, a) -> Otyp_attribute (typ t, a)
  | Otyp_abstract | Otyp_open | Otyp_stuff _ | Otyp_var _ -> t

and constructor (c : out_constructor) : out_constructor =
  { c with ocstr_args = List.map typ c.ocstr_args; ocstr_return_type = Option.map typ c.ocstr_return_type }

let rec module_type (m : out_module_type) : out_module_type =
  match m with
  | Omty_abstract -> m
  | Omty_functor (p, m) -> Omty_functor (Option.map (fun (n, t) -> (n, module_type t)) p, module_type m)
  | Omty_ident i -> Omty_ident (ident i)
  | Omty_signature l -> Omty_signature (List.map item l)
  | Omty_alias i -> Omty_alias (ident i)

and item (s : out_sig_item) : out_sig_item =
  match s with
  | Osig_typext (e, x) -> Osig_typext ({ e with oext_args = List.map typ e.oext_args; oext_ret_type = Option.map typ e.oext_ret_type }, x)
  | Osig_modtype (n, m) -> Osig_modtype (n, module_type m)
  | Osig_module (n, m, r) -> Osig_module (n, module_type m, r)
  | Osig_type (d, r) -> Osig_type ({ d with otype_type = typ d.otype_type; otype_cstrs = List.map (fun (a, b) -> (typ a, typ b)) d.otype_cstrs }, r)
  | Osig_value v -> Osig_value { v with oval_type = typ v.oval_type }
  | Osig_class _ | Osig_class_type _ | Osig_ellipsis -> s

let phrase (p : out_phrase) : out_phrase =
  match p with
  | Ophr_eval (v, t) -> Ophr_eval (value v, typ t)
  | Ophr_signature l -> Ophr_signature (List.map (fun (i, v) -> (item i, Option.map value v)) l)
  | Ophr_exception (e, v) -> Ophr_exception (e, value v)

let () =
  let before f printer =
    let show = !printer in
    printer := fun ppf x -> show ppf (f x)
  in
  before ident Oprint.out_ident;
  before value Oprint.out_value;
  before typ Oprint.out_type;
  before item Oprint.out_sig_item;
  before phrase Oprint.out_phrase;
  before phrase Toploop.print_out_phrase
