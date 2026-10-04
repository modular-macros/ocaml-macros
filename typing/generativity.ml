(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                         The OCaml programmers                          *)
(*                                                                        *)
(*   Copyright 2026 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

open Types
open Typedtree

type unpack =
  | Choosing
  | Spliced
  | Unknown_functor

type t =
  { unpacks : unpack option;
    functors : string list;
    mentions : (string option * string) list }

let none = { unpacks = None; functors = []; mentions = [] }

type pending =
  { pend_loc : Location.t;
    pend_env : Env.t;
    pend_mty : Types.module_type }

let rec has_abstract_type env mty =
  match Mtype.scrape env mty with
  | Mty_signature sg -> List.exists (item_has_abstract_type env) sg
  | Mty_functor (_, _, res) -> has_abstract_type env res
  | Mty_ident _ -> true
  | Mty_alias _ -> false

and item_has_abstract_type env = function
  | Sig_type (_, { type_kind = Type_abstract _; type_manifest = None; _ },
              _, _) ->
      true
  | Sig_module (_, _, md, _, _) -> has_abstract_type env md.md_type
  | Sig_type _ | Sig_value _ | Sig_typext _ | Sig_modtype _
  | Sig_class _ | Sig_class_type _ -> false

let rec can_choose env mty =
  match Mtype.scrape env mty with
  | Mty_functor (_, Unit, res) -> has_abstract_type env res
  | Mty_functor (_, Named _, res) -> can_choose env res
  | Mty_signature _ | Mty_ident _ | Mty_alias _ -> false

let rec dotted = function
  | Path.Pident id -> Ident.name id
  | Path.Pdot (p, s) -> dotted p ^ "." ^ s
  | Path.Papply (p, _) -> dotted p
  | Path.Pextra_ty (p, _) -> dotted p

type functor_info =
  { chooses : unpack option;
    applies : string list;
    arity : int }

type value =
  | Functor of functor_info
  | Structure of (string * value) list
  | External of Path.t
  | Unknown

type acc =
  { mutable a_mentions : string list;
    mutable a_pending : pending list;
    mutable a_values : value Ident.Map.t }

type ctx =
  { in_functor : bool;
    found : unpack -> unit;
    mention : string -> unit }

let stronger how = function
  | Some Choosing as c -> c
  | _ -> Some how

let add_new x l = if List.mem x l then l else x :: l

let component v s =
  match v with
  | Structure items -> Option.value ~default:Unknown (List.assoc_opt s items)
  | External p -> External (Path.Pdot (p, s))
  | Functor _ | Unknown -> Unknown

let rec denote acc = function
  | Path.Pident id when Ident.persistent id -> External (Path.Pident id)
  | Path.Pident id ->
      Option.value ~default:Unknown (Ident.Map.find_opt id acc.a_values)
  | Path.Pdot (p, s) -> component (denote acc p) s
  | Path.Papply _ | Path.Pextra_ty _ -> Unknown

let denote_in acc env p =
  denote acc (try Env.normalize_module_path None env p with Not_found -> p)

let external_name env p =
  dotted (try Env.normalize_module_path None env p with Not_found -> p)

let rec parameters m =
  match m.mod_desc with
  | Tmod_constraint (m, _, _, _) -> parameters m
  | Tmod_functor (_, _, body) ->
      let n, body = parameters body in
      (n + 1, body)
  | _ -> (0, m)

let rec eval acc ctx m =
  match m.mod_desc with
  | Tmod_ident (p, _) -> denote_in acc m.mod_env p
  | Tmod_structure str -> Structure (structure acc ctx str)
  | Tmod_constraint (m, _, _, _) -> eval acc ctx m
  | Tmod_functor _ -> Functor (definition acc m)
  | Tmod_unpack (e, mty) ->
      if has_abstract_type m.mod_env mty then begin
        match e.exp_desc with
        | Texp_pack me ->
            ignore (eval acc ctx me)
        | Texp_splice _ when not ctx.in_functor ->
            acc.a_pending <-
              { pend_loc = e.exp_loc; pend_env = m.mod_env; pend_mty = mty }
              :: acc.a_pending
        | _ -> ctx.found Choosing
      end;
      Unknown
  | Tmod_apply _ | Tmod_apply_unit _ -> apply acc ctx m; Unknown

and definition acc m =
  let arity, body = parameters m in
  let chooses = ref None and applies = ref [] in
  let ctx =
    { in_functor = true;
      found = (fun how -> chooses := stronger how !chooses);
      mention = (fun p -> applies := add_new p !applies) }
  in
  ignore (eval acc ctx body);
  { chooses = !chooses; applies = List.rev !applies; arity }

and apply acc ctx m =
  let rec spine apps m =
    match m.mod_desc with
    | Tmod_apply (_, f, _, _) | Tmod_apply_unit (_, f) -> spine (m :: apps) f
    | Tmod_constraint (f, _, _, _) -> spine apps f
    | _ -> (apps, m)
  in
  let apps, head = spine [] m in
  let resolved =
    match head.mod_desc with
    | Tmod_ident (p, _) -> begin
        match denote_in acc head.mod_env p with
        | Functor f ->
            Option.iter ctx.found f.chooses;
            List.iter ctx.mention f.applies;
            f.arity
        | External p ->
            ctx.mention (external_name head.mod_env p);
            List.length apps
        | Structure _ | Unknown -> 0
      end
    | Tmod_functor _ ->
        let arity, body = parameters head in
        ignore (eval acc ctx body);
        arity
    | _ -> ignore (eval acc ctx head); 0
  in
  List.iteri
    (fun i app ->
       match app.mod_desc with
       | Tmod_apply (_, _, arg, _) -> ignore (eval acc ctx arg)
       | Tmod_apply_unit _ ->
           if i >= resolved && has_abstract_type app.mod_env app.mod_type
           then ctx.found Unknown_functor
       | _ -> ())
    apps

and structure acc ctx str =
  List.fold_left (item acc ctx) [] str.str_items

and item acc ctx items si =
  match si.str_desc with
  | Tstr_module mb -> bind acc items mb.mb_id (eval acc ctx mb.mb_expr)
  | Tstr_recmodule mbs ->
      List.iter (fun mb -> ignore (bind acc [] mb.mb_id Unknown)) mbs;
      let values = List.map (fun mb -> (mb, eval acc ctx mb.mb_expr)) mbs in
      List.fold_left (fun items (mb, v) -> bind acc items mb.mb_id v)
        items values
  | Tstr_include incl ->
      bind_signature acc items incl.incl_type (eval acc ctx incl.incl_mod)
  | Tstr_open od ->
      ignore
        (bind_signature acc [] od.open_bound_items (eval acc ctx od.open_expr));
      items
  | Tstr_eval _ | Tstr_value _ | Tstr_primitive _ | Tstr_type _
  | Tstr_typext _ | Tstr_exception _ | Tstr_modtype _ | Tstr_class _
  | Tstr_class_type _ | Tstr_attribute _ -> items

and bind acc items id v =
  match id with
  | None -> items
  | Some id ->
      acc.a_values <- Ident.Map.add id v acc.a_values;
      (Ident.name id, v) :: items

and bind_signature acc items sg v =
  List.fold_left
    (fun items -> function
       | Sig_module (id, _, _, _, _) ->
           bind acc items (Some id) (component v (Ident.name id))
       | _ -> items)
    items sg

let exported env sg top =
  let functors = ref [] and mentions = ref [] in
  let rec signature prefix v sg =
    List.iter
      (function
        | Sig_module (id, _, md, _, _) ->
            let s = Ident.name id in
            module_ (prefix ^ s) (component v s) md.md_type
        | _ -> ())
      sg
  and module_ name v mty =
    match v, Mtype.scrape env mty with
    | _, Mty_alias _ -> ()
    | _, Mty_signature sg -> signature (name ^ ".") v sg
    | Functor f, mty ->
        if f.chooses <> None || beyond f.arity mty then
          functors := name :: !functors;
        List.iter (fun p -> mentions := (Some name, p) :: !mentions) f.applies
    | External p, Mty_functor _ ->
        mentions := (Some name, external_name env p) :: !mentions
    | Unknown, mty when can_choose env mty -> functors := name :: !functors
    | (External _ | Structure _ | Unknown), _ -> ()
  and beyond n mty =
    match n, Mtype.scrape env mty with
    | 0, mty -> can_choose env mty
    | n, Mty_functor (_, _, res) -> beyond (n - 1) res
    | _ -> false
  in
  signature "" top sg;
  (List.rev !functors, List.rev !mentions)

let of_implementation (impl : implementation) : t * pending list =
  let unpacks = ref None in
  let acc = { a_mentions = []; a_pending = []; a_values = Ident.Map.empty } in
  let ctx =
    { in_functor = false;
      found = (fun how -> unpacks := stronger how !unpacks);
      mention = (fun p -> acc.a_mentions <- add_new p acc.a_mentions) }
  in
  let top = Structure (structure acc ctx impl.structure) in
  let env =
    Env.add_signature impl.signature impl.structure.str_final_env in
  let functors, exported_mentions = exported env impl.signature top in
  ({ unpacks = !unpacks;
     functors;
     mentions =
       List.rev_map (fun p -> (None, p)) acc.a_mentions @ exported_mentions },
   List.rev acc.a_pending)

let rec strip m =
  match m.mod_desc with
  | Tmod_constraint (m, _, _, _) -> strip m
  | _ -> m

let module_bindings str =
  let bound = ref Ident.Map.empty in
  let rec structure str = List.iter item str.str_items
  and item si =
    match si.str_desc with
    | Tstr_module mb -> binding mb
    | Tstr_recmodule mbs -> List.iter binding mbs
    | _ -> ()
  and binding mb =
    Option.iter
      (fun id -> bound := Ident.Map.add id mb.mb_expr.mod_type !bound)
      mb.mb_id;
    match (strip mb.mb_expr).mod_desc with
    | Tmod_structure str -> structure str
    | _ -> ()
  in
  structure str;
  !bound

let spliced g =
  match g.unpacks with
  | Some (Choosing | Unknown_functor) -> g
  | None | Some Spliced -> { g with unpacks = Some Spliced }

type reason =
  | Unpacks of unpack
  | Applies of string

let names marked path =
  String.equal marked path
  || (String.length path > String.length marked
      && String.starts_with ~prefix:(marked ^ ".") path)

let generative (units : (string * t) list) =
  let marked = ref [] in
  List.iter
    (fun (unit, g) ->
       List.iter (fun f -> marked := (unit ^ "." ^ f) :: !marked) g.functors)
    units;
  let applies_marked p = List.exists (fun m -> names m p) !marked in
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter
      (fun (unit, g) ->
         List.iter
           (function
             | Some f, p ->
                 let f = unit ^ "." ^ f in
                 if applies_marked p && not (List.mem f !marked) then begin
                   marked := f :: !marked; changed := true
                 end
             | None, _ -> ())
           g.mentions)
      units
  done;
  List.filter_map
    (fun (unit, g) ->
       match g.unpacks with
       | Some how -> Some (unit, Unpacks how)
       | None ->
         List.find_map
           (function
             | None, p when applies_marked p -> Some (unit, Applies p)
             | _ -> None)
           g.mentions)
    units

let describe_through = function
  | [] -> "directly"
  | through -> "through " ^ String.concat ", " through

let chooses = "chooses the representation of a type when it is initialized"

let describe = function
  | Unpacks Choosing ->
      [ chooses;
        "by a first-class module that it unpacks at the top level of its \
         structure" ]
  | Unpacks Spliced ->
      [ "may choose the representation of a type when it is initialized";
        "by a first-class module that it unpacks at the top level of its \
         structure";
        "which a splice builds with code not seen to denote one module" ]
  | Unpacks Unknown_functor ->
      [ "may choose the representation of a type when it is initialized";
        "by applying to () a functor not seen to denote a functor \
         definition" ]
  | Applies f ->
      [ chooses;
        Printf.sprintf
          "by applying the functor %s, whose body unpacks a first-class module"
          f ]
