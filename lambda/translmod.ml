(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Translation from typed abstract syntax to lambda terms,
   for the module language *)

open Misc
open Asttypes
open Path
open Types
open Typedtree
open Lambda
open Translobj
open Translcore
open Translclass
open Debuginfo.Scoped_location

type unsafe_component =
  | Unsafe_module_binding
  | Unsafe_functor
  | Unsafe_non_function
  | Unsafe_typext

type unsafe_info =
  | Unsafe of {
      reason:unsafe_component;
      loc:Location.t;
      path: Path.t
    }
  | Unnamed

type error =
  Circular_dependency of (Ident.t * unsafe_info) list
| Conflicting_inline_attributes
| Template_restriction of string
| Static_quotes_local of Ident.t

exception Error of Location.t * error


let true_compile_world ctx = ctx.world = Compile_world
let in_compile_world ctx = true_compile_world ctx && not ctx.single_block
let in_run_world ctx = not (in_compile_world ctx)

let in_world ctx world f = f { ctx with world }

let compile_time_coercion ~ctx env mty cc =
  if not (in_compile_world ctx) then cc
  else match cc with
  | Tcoerce_none -> Tcoerce_none
  | _ ->
      if Mtype.has_macro_components env mty
      then Includemod.compile_time_record_coercion env mty cc
      else Tcoerce_none

let unit_compile_time_coercion ~ctx str cc =
  compile_time_coercion ~ctx str.str_final_env (Mty_signature str.str_type) cc

let compile_time_code_has_block env path =
  List.mem (-1) (Env.module_shifts env path)

let rec block_by_type loc env mty part =
  match Env.scrape_alias env mty with
  | Mty_signature sg ->
      let has_part = Mtype.has_macro_components env mty in
      let env =
        List.fold_left
          (fun env item ->
             match item with
             | Sig_module (id, pres, md, _, _) ->
                 Env.add_module_declaration ~check:false id pres md env
             | Sig_modtype (id, decl, _) -> Env.add_modtype id decl env
             | Sig_value _ | Sig_type _ | Sig_typext _
             | Sig_class _ | Sig_class_type _ -> env)
          env sg
      in
      let part, bind =
        match part with
        | Lvar _ -> part, Fun.id
        | _ ->
            let id = Ident.create_local "let" in
            Lvar id, (fun block -> Llet (Strict, Pgenval, id, part, block))
      in
      let read pos =
        if has_part
        then Lprim (Pfield (pos, Pointer, Mutable), [part], loc)
        else lambda_unit
      in
      let member pos = function
        | Sig_module (_, _, md, _, _) ->
            (match block_by_type loc env md.md_type (read pos) with
             | Some block -> true, block
             | None -> false, read pos)
        | Sig_value (_, vd, _) when Types.val_serving_level vd < 0 ->
            false, read pos
        | Sig_typext (_, ext, _, _) when ext.ext_static -> false, read pos
        | _ -> false, lambda_unit
      in
      let members =
        List.mapi member (List.filter Includemod.is_runtime_component sg)
      in
      if has_part && not (List.exists fst members) then None
      else
        let block =
          Lprim (Pmakeblock (0, Immutable, None), List.map snd members, loc)
        in
        Some (if has_part then bind block else block)
  | _ -> None

let rec transl_module_path ~ctx loc env path =
  let compile_world =
    true_compile_world ctx && not (Translcore.in_quotation ctx)
  in
  match path with
  | Path.Pident id
    when Ident.Set.mem id ctx.unit_state.hidden_application_binders ->
      Lvar id
  | _ ->
  if not compile_world
     || (ctx.single_block && compile_time_code_has_block env path)
  then Lambda.transl_module_path loc env path
  else
    match Env.find_module path env with
    | exception Not_found -> Lconst const_unit
    | md ->
        let part =
          if not (Mtype.has_macro_components env md.md_type)
          then Lconst const_unit
          else
            let rec named mty =
              match mty with
              | Mty_alias p ->
                  (match Env.find_module p env with
                   | md -> named md.md_type
                   | exception Not_found -> mty)
              | _ -> mty
            in
            let mty = named md.md_type in
            if Mtype.has_macro_components ~expand_aliases:false env mty
            then transl_module_macros_path loc env path
            else block_of_aliases ~ctx loc env mty
        in
        if ctx.single_block then
          Option.value (block_by_type loc env md.md_type part) ~default:part
        else part

and block_of_aliases ~ctx loc env mty =
  match Mtype.scrape env mty with
  | Mty_signature sg ->
      let env =
        List.fold_left
          (fun env item ->
             match item with
             | Sig_module (id, pres, md, _, _) ->
                 Env.add_module_declaration ~check:false id pres md env
             | Sig_modtype (id, decl, _) -> Env.add_modtype id decl env
             | Sig_value _ | Sig_type _ | Sig_typext _
             | Sig_class _ | Sig_class_type _ -> env)
          env sg
      in
      let member = function
        | Sig_module (_, _, { md_type = Mty_alias p; _ }, _, _) ->
            transl_module_path ~ctx loc env p
        | Sig_module (_, _, md, _, _)
          when Mtype.has_macro_components env md.md_type ->
            block_of_aliases ~ctx loc env md.md_type
        | _ -> lambda_unit
      in
      Lprim (Pmakeblock (0, Immutable, None),
             List.map member (List.filter Includemod.is_runtime_component sg),
             loc)
  | Mty_functor (Plain, param, body) ->
      let env =
        match param with
        | Unit | Named (None, _) -> env
        | Named (Some id, arg) ->
            Env.add_module ~noalias:true id Mp_present arg env
      in
      block_of_aliases ~ctx loc env body
  | Mty_functor (Template, _, _) | Mty_ident _ | Mty_alias _ -> lambda_unit

let cons_opt x_opt xs =
  match x_opt with
  | None -> xs
  | Some x -> x :: xs

(* Keep track of the root path (from the root of the namespace to the
   currently compiled module expression).  Useful for naming extensions. *)

let global_path glob = Some(Pident glob)
let functor_path path param =
  match path with
    None -> None
  | Some p -> Some(Papply(p, Pident param))
let field_path path field =
  match path with
    None -> None
  | Some p -> Some(Pdot(p, Ident.name field))

(* Compile type extensions *)

let transl_extension ~ctx ~scopes env rootpath ext =
  if ext.ext_type.ext_static = in_compile_world ctx
  then
    transl_extension_constructor ~scopes env
      (field_path rootpath ext.ext_id) ext
  else Lconst const_unit

let transl_type_extension ~ctx ~scopes env rootpath tyext body =
  List.fold_right
    (fun ext body ->
      let lam = transl_extension ~ctx ~scopes env rootpath ext in
      Llet(Strict, Pgenval, ext.ext_id, lam, body))
    tyext.tyext_constructors
    body

(* Compile a coercion *)

let rec apply_coercion ~ctx loc strict restr arg =
  match restr with
    Tcoerce_none ->
      arg
  | Tcoerce_structure(pos_cc_list, id_pos_list) ->
      name_lambda strict arg (fun id ->
        let get_field pos =
          if pos < 0 then lambda_unit
          else Lprim(Pfield (pos, Pointer, Mutable), [Lvar id], loc)
        in
        let lam =
          Lprim(Pmakeblock(0, Immutable, None),
                List.map (apply_coercion_field ~ctx loc get_field) pos_cc_list,
                loc)
        in
        wrap_id_pos_list ~ctx loc id_pos_list get_field lam)
  | Tcoerce_functor(face, cc_arg, cc_res) ->
      (match face with
       | Fcf_mixed when in_compile_world ctx ->
           apply_coercion ~ctx loc strict cc_res arg
       | Fcf_template {static_argument; static_result}
         when in_compile_world ctx ->
           coerce_template_component ~ctx loc strict cc_arg cc_res
             static_argument static_result arg
       | Fcf_template _ ->
           (match template_coercion_roots ~ctx loc cc_arg cc_res with
            | [] -> arg
            | roots ->
                Lprim (Pmakeblock (0, Immutable, None),
                       arg :: List.map (fun r -> Lvar r) roots, loc))
       | _ ->
           let param = Ident.create_local "funarg" in
           let carg = apply_coercion ~ctx loc Alias cc_arg (Lvar param) in
           apply_coercion_result ~ctx loc strict arg [param, Pgenval] [carg]
             cc_res)
  | Tcoerce_primitive { pc_loc = _; pc_desc; pc_env; pc_type; } ->
      Translprim.transl_primitive loc pc_desc pc_env pc_type None
  | Tcoerce_alias (env, path, cc) ->
      let lam = transl_module_path ~ctx loc env path in
      name_lambda strict arg
        (fun _ -> apply_coercion ~ctx loc Alias cc lam)

and apply_coercion_field ~ctx loc get_field (pos, cc) =
  apply_coercion ~ctx loc Alias cc (get_field pos)

and template_coercion_roots ~ctx loc cc_arg cc_res =
  let roots cc = match cc with
    | Tcoerce_none -> Ident.Set.empty
    | _ ->
        let operand = Ident.create_local "*operand*" in
        let code = in_world ctx Run_world @@ fun ctx ->
          apply_coercion ~ctx loc Strict cc (Lvar operand)
        in
        Ident.Set.remove operand (free_variables code)
  in
  Ident.Set.elements
    (Ident.Set.filter (fun r -> not (Ident.global r))
       (Ident.Set.union (roots cc_arg) (roots cc_res)))

and coerce_template_component ~ctx loc strict cc_arg cc_res
      static_argument cc_record arg =
  name_lambda strict arg (fun id ->
    let xm = Ident.create_local "*xm*" in
    let pr = Ident.create_local "*tcpair*" in
    let field n = Lprim (Pfield (n, Pointer, Immutable), [Lvar pr], loc) in
    let record = apply_coercion ~ctx loc Strict cc_record (field 0) in
    let roots =
      List.map (fun r -> r, Ident.create_local "*root*")
        (template_coercion_roots ~ctx loc cc_arg cc_res)
    in
    let dyn =
      match cc_arg, cc_res, roots with
      | Tcoerce_none,
        (Tcoerce_none | Tcoerce_functor (Fcf_template _, _, _)), [] ->
          field 1
      | _ ->
          let envc = Ident.create_local "*envcode*" in
          let report = Ident.create_local "*report*" in
          let frag = Ident.create_local "*frag*" in
          let env = lsplice (Lvar envc) in
          let proj n lam =
            Lprim (Pfield (n, Pointer, Immutable), [lam], Loc_unknown)
          in
          let original_env =
            match cc_arg, roots with
            | Tcoerce_none, [] -> Lvar envc
            | _ ->
                let pair = Ident.create_local "*env*" in
                let slot = proj 0 (Lvar pair) in
                let original_slot = if roots = [] then slot else proj 0 slot in
                let argument =
                  in_world ctx Run_world @@ fun ctx ->
                  apply_coercion ~ctx loc Strict cc_arg (proj 1 (Lvar pair))
                in
                let root_subst =
                  Ident.Map.of_list
                    (List.mapi (fun i (r, _) -> r, proj (i + 1) slot) roots)
                in
                let argument =
                  Lambda.subst (fun _ _ env -> env) root_subst argument
                in
                Translquote.quote_expression
                  (Llet (Strict, Pgenval, pair, env,
                         Lprim (Pmakeblock (0, Immutable, None),
                                [original_slot; argument], Loc_unknown)))
          in
          let rec through_environment lam =
            match lam with
            | Lvar r ->
                (match List.find_opt (fun (r', _) -> Ident.same r r') roots
                 with
                 | Some (_, code) -> lsplice (Lvar code)
                 | None -> lam)
            | Lsplice _ -> lam
            | _ -> Lambda.shallow_map through_environment lam
          in
          let bind_roots body =
            fst
              (List.fold_left
                 (fun (body, n) (_, code) ->
                    Llet (Strict, Pgenval, code,
                          proj 0
                            (Translquote.quote_expression
                               (proj n (proj 0 env))),
                          body),
                    n + 1)
                 (body, 1) roots)
          in
          let coerced_frag =
            in_world ctx Run_world @@ fun ctx ->
            through_environment
              (apply_coercion ~ctx loc Strict cc_res (lsplice (Lvar frag)))
          in
          lfunction ~kind:Curried
            ~params:[ (report, Pgenval); (envc, Pgenval) ] ~return:Pgenval
            ~attr:default_function_attribute ~loc
            ~body:(Llet (Strict, Pgenval, frag,
                     Lapply { ap_func = field 1;
                              ap_args = [ Lvar report; original_env ];
                              ap_loc = loc;
                              ap_tailcall = Default_tailcall;
                              ap_inlined = Default_inline;
                              ap_specialised = Default_specialise },
                     bind_roots (Translquote.module_builder coerced_frag)))
    in
    let static_arg =
      match static_argument with
      | None -> lambda_unit
      | Some cc -> apply_coercion ~ctx loc Strict cc (Lvar xm)
    in
    lfunction ~kind:Curried ~params:[xm, Pgenval] ~return:Pgenval
      ~attr:default_function_attribute ~loc
      ~body:(Llet (Strict, Pgenval, pr,
               Lapply { ap_func = Lvar id;
                        ap_args = [ static_arg ];
                        ap_loc = loc; ap_tailcall = Default_tailcall;
                        ap_inlined = Default_inline;
                        ap_specialised = Default_specialise },
               Lprim (Pmakeblock (0, Immutable, None), [record; dyn],
                      loc))))

and apply_coercion_result ~ctx loc strict funct params args cc_res =
  match cc_res with
  | Tcoerce_functor((Fcf_plain | Fcf_mixed), cc_arg, cc_res) ->
    let param = Ident.create_local "funarg" in
    let arg = apply_coercion ~ctx loc Alias cc_arg (Lvar param) in
    apply_coercion_result ~ctx loc strict funct
      ((param, Pgenval) :: params) (arg :: args) cc_res
  | _ ->
      name_lambda strict funct
        (fun id ->
           lfunction
             ~kind:Curried
             ~params:(List.rev params)
             ~return:Pgenval
             ~attr:{ default_function_attribute with
                        is_a_functor = true;
                        stub = true;
                        may_fuse_arity = true; }
             ~loc
             ~body:(apply_coercion ~ctx
                   loc Strict cc_res
                   (Lapply{
                      ap_loc=loc;
                      ap_func=Lvar id;
                      ap_args=List.rev args;
                      ap_tailcall=Default_tailcall;
                      ap_inlined=Default_inline;
                      ap_specialised=Default_specialise;
                    })))

and wrap_id_pos_list ~ctx loc id_pos_list get_field lam =
  let fv = free_variables lam in
  (*Format.eprintf "%a@." Printlambda.lambda lam;
  Ident.Set.iter (fun id -> Format.eprintf "%a " Ident.print id) fv;
  Format.eprintf "@.";*)
  let (lam, _fv, s) =
    List.fold_left (fun (lam, fv, s) (id',pos,c) ->
      if Ident.Set.mem id' fv then
        let id'' = Ident.create_local (Ident.name id') in
        let rhs = apply_coercion ~ctx loc Alias c (get_field pos) in
        let fv_rhs = free_variables rhs in
        (Llet(Alias, Pgenval, id'', rhs, lam),
         Ident.Set.union fv fv_rhs,
         Ident.Map.add id' id'' s)
      else (lam, fv, s))
      (lam, fv, Ident.Map.empty) id_pos_list
  in
  if s == Ident.Map.empty then lam else Lambda.rename s lam


let rec compose_coercions c1 c2 =
  match (c1, c2) with
    (Tcoerce_none, c2) -> c2
  | (c1, Tcoerce_none) -> c1
  | (Tcoerce_structure (pc1, ids1), Tcoerce_structure (pc2, ids2)) ->
      let v2 = Array.of_list pc2 in
      let ids1 =
        List.map (fun (id,pos1,c1) ->
            if pos1 < 0 then (id, pos1, c1)
            else
              let (pos2,c2) = v2.(pos1) in
              (id, pos2, compose_coercions c1 c2))
          ids1
      in
      Tcoerce_structure
        (List.map
           (fun pc ->
              match pc with
              | p, _ when p < 0 ->
                  pc
              | _, (Tcoerce_primitive _ | Tcoerce_alias _) ->
                (* These cases do not take an argument (the position is -1),
                   so they do not need adjusting. *)
                pc
              | (p1, c1) ->
                let (p2, c2) = v2.(p1) in
                (p2, compose_coercions c1 c2))
          pc1,
         ids1 @ ids2)
  | (Tcoerce_functor(face1, arg1, res1), Tcoerce_functor(face2, arg2, res2)) ->
      let face =
        match face1, face2 with
        | Fcf_template outer, Fcf_template inner ->
            let static_argument =
              match inner.static_argument, outer.static_argument with
              | Some i, Some o -> Some (compose_coercions i o)
              | None, _ | _, None -> None
            in
            Fcf_template {
              static_argument;
              static_result =
                compose_coercions outer.static_result inner.static_result }
        | face, _ -> face
      in
      Tcoerce_functor(face, compose_coercions arg2 arg1,
                      compose_coercions res1 res2)
  | (c1, Tcoerce_alias (env, path, c2)) ->
      Tcoerce_alias (env, path, compose_coercions c1 c2)
  | (_, _) ->
      fatal_error "Translmod.compose_coercions"

(* Record the primitive declarations occurring in the module compiled *)

let primitive_declarations = ref ([] : Primitive.description list)
let record_primitive = function
  | {val_kind=Val_prim p;val_loc} ->
      Translprim.check_primitive_arity val_loc p;
      primitive_declarations := p :: !primitive_declarations
  | _ -> ()

(* Utilities for compiling "module rec" definitions *)

let mod_prim = Lambda.transl_prim "CamlinternalMod"

let undefined_location loc =
  let (fname, line, char) = Location.get_pos_info loc.Location.loc_start in
  Lconst(Const_block(0,
                     [Const_immstring fname;
                      const_int line;
                      const_int char]))

exception Initialization_failure of unsafe_info

let init_shape id modl =
  let rec init_shape_mod path loc env mty =
    match Mtype.scrape env mty with
      Mty_ident _
    | Mty_alias _ ->
        let info = Unsafe {reason=Unsafe_module_binding;loc; path} in
        raise (Initialization_failure info)
    | Mty_signature sg ->
        Const_block(0, [Const_block(0, init_shape_struct path env sg)])
    | Mty_functor _ ->
        (* can we do better? *)
        let info = Unsafe {reason=Unsafe_functor;loc; path} in
        raise (Initialization_failure info)
  and init_shape_struct path env sg =
    match sg with
      [] -> []
    | Sig_value(subid, {val_kind=Val_reg; val_type=ty; val_loc=loc},_) :: rem ->
        let new_path = Pdot(path, Ident.name subid) in
        let init_v =
          match get_desc (Ctype.expand_head env ty) with
            Tarrow(_,_,_,_) | Tfunctor(_,_,_,_) ->
              const_int 0 (* camlinternalMod.Function *)
          | Tconstr(p, _, _) when Path.same p Predef.path_lazy_t ->
              const_int 1 (* camlinternalMod.Lazy *)
          | _ ->
              let info =
                Unsafe {reason=Unsafe_non_function; loc; path=new_path} in
              raise (Initialization_failure info)
        in
        init_v :: init_shape_struct new_path env rem
    | Sig_value(_, {val_kind=Val_prim _}, _) :: rem ->
        init_shape_struct path env rem
    | Sig_value _ :: _rem ->
        assert false
    | Sig_type(id, tdecl, _, _) :: rem ->
        init_shape_struct path (Env.add_type ~check:false id tdecl env) rem
    | Sig_typext (subid, {ext_loc=loc},_,_) :: _ ->
        let new_path = Pdot(path, Ident.name subid) in
        let info = Unsafe {reason=Unsafe_typext; loc; path=new_path} in
        raise (Initialization_failure info)
    | Sig_module(id, Mp_present, md, _, _) :: rem ->
        init_shape_mod (
          Pdot(path, Ident.name id)) md.md_loc env md.md_type ::
        init_shape_struct path (Env.add_module_declaration ~check:false
                             id Mp_present md env) rem
    | Sig_module(id, Mp_absent, md, _, _) :: rem ->
        init_shape_struct
          path (Env.add_module_declaration ~check:false
                             id Mp_absent md env) rem
    | Sig_modtype(id, minfo, _) :: rem ->
        init_shape_struct path (Env.add_modtype id minfo env) rem
    | Sig_class _ :: rem ->
        const_int 2 (* camlinternalMod.Class *)
        :: init_shape_struct path env rem
    | Sig_class_type _ :: rem ->
        init_shape_struct path env rem
  in
  try
    Ok(undefined_location modl.mod_loc,
      Lconst(
        init_shape_mod (Path.Pident id) modl.mod_loc modl.mod_env modl.mod_type)
      )
  with Initialization_failure reason -> Result.Error(reason)

(* Reorder bindings to honor dependencies.  *)

type binding_status =
  | Undefined
  | Inprogress of int option (** parent node *)
  | Defined

type id_or_ignore_loc =
  | Id of Ident.t
  | Ignore_loc of Lambda.scoped_location

let extract_unsafe_cycle id status init cycle_start =
  let info i = match init.(i) with
    | Result.Error r ->
        begin match id.(i) with
        | Id id -> id, r
        | Ignore_loc _ ->
            assert false (* Can't refer to something without a name. *)
        end
    | Ok _ -> assert false in
  let rec collect stop l i = match status.(i) with
    | Inprogress None | Undefined | Defined -> assert false
    | Inprogress Some i when i = stop -> info i :: l
    | Inprogress Some i -> collect stop (info i::l) i in
  collect cycle_start [] cycle_start

let reorder_rec_bindings bindings =
  let id = Array.of_list (List.map (fun (id,_,_,_) -> id) bindings)
  and loc = Array.of_list (List.map (fun (_,loc,_,_) -> loc) bindings)
  and init = Array.of_list (List.map (fun (_,_,init,_) -> init) bindings)
  and rhs = Array.of_list (List.map (fun (_,_,_,rhs) -> rhs) bindings) in
  let fv = Array.map Lambda.free_variables rhs in
  let num_bindings = Array.length id in
  let status = Array.make num_bindings Undefined in
  let res = ref [] in
  let is_unsafe i = match init.(i) with
    | Ok _ -> false
    | Result.Error _ -> true in
  let init_res i = match init.(i) with
    | Result.Error _ -> None
    | Ok(a,b) -> Some(a,b) in
  let rec emit_binding parent i =
    match status.(i) with
      Defined -> ()
    | Inprogress _ ->
        status.(i) <- Inprogress parent;
        let cycle = extract_unsafe_cycle id status init i in
        raise(Error(loc.(i), Circular_dependency cycle))
    | Undefined ->
        if is_unsafe i then begin
          status.(i) <- Inprogress parent;
          for j = 0 to num_bindings - 1 do
            match id.(j) with
            | Id id when Ident.Set.mem id fv.(i) -> emit_binding (Some i) j
            | _ -> ()
          done
        end;
        res := (id.(i), init_res i, rhs.(i)) :: !res;
        status.(i) <- Defined in
  for i = 0 to num_bindings - 1 do
    match status.(i) with
      Undefined -> emit_binding None i
    | Inprogress _ -> assert false
    | Defined -> ()
  done;
  List.rev !res

(* Generate lambda-code for a reordered list of bindings *)

let eval_rec_bindings bindings cont =
  let rec bind_inits = function
    [] ->
      bind_strict bindings
  | (Ignore_loc _, _, _) :: rem
  | (_, None, _) :: rem ->
      bind_inits rem
  | (Id id, Some(loc, shape), _rhs) :: rem ->
      Llet(Strict, Pgenval, id,
           Lapply{
             ap_loc=Loc_unknown;
             ap_func=mod_prim "init_mod";
             ap_args=[loc; shape];
             ap_tailcall=Default_tailcall;
             ap_inlined=Default_inline;
             ap_specialised=Default_specialise;
           },
           bind_inits rem)
  and bind_strict = function
    [] ->
      patch_forwards bindings
  | (Ignore_loc loc, None, rhs) :: rem ->
      Lsequence(Lprim(Pignore, [rhs], loc), bind_strict rem)
  | (Id id, None, rhs) :: rem ->
      Llet(Strict, Pgenval, id, rhs, bind_strict rem)
  | (_id, Some _, _rhs) :: rem ->
      bind_strict rem
  and patch_forwards = function
    [] ->
      cont
  | (Ignore_loc _, _, _rhs) :: rem
  | (_, None, _rhs) :: rem ->
      patch_forwards rem
  | (Id id, Some(_loc, shape), rhs) :: rem ->
      Lsequence(
        Lapply {
          ap_loc=Loc_unknown;
          ap_func=mod_prim "update_mod";
          ap_args=[shape; Lvar id; rhs];
          ap_tailcall=Default_tailcall;
          ap_inlined=Default_inline;
          ap_specialised=Default_specialise;
        },
        patch_forwards rem)
  in
    bind_inits bindings

let compile_recmodule ~scopes compile_rhs bindings cont =
  eval_rec_bindings
    (reorder_rec_bindings
       (List.map
          (fun {mb_id=id; mb_name; mb_expr=modl; _} ->
             let id_or_ignore_loc, shape =
               match id with
               | None ->
                 let loc = of_location ~scopes mb_name.loc in
                 Ignore_loc loc, Result.Error Unnamed
               | Some id -> Id id, init_shape id modl
             in
             (id_or_ignore_loc, modl.mod_loc, shape, compile_rhs id modl))
          bindings))
    cont

(* Code to translate class entries in a structure *)

let transl_class_bindings ~ctx ~scopes cl_list =
  let ids = List.map (fun (ci, _) -> ci.ci_id_class) cl_list in
  (ids,
   List.map
     (fun ({ci_id_class=id; ci_expr=cl; ci_virt=vf}, meths) ->
       let def, rkind = transl_class ~ctx ~scopes ids id meths cl vf in
       (id, rkind, def))
     cl_list)

(* Compile one or more functors, merging curried functors to produce
   multi-argument functors.  Any [@inline] attribute on a functor that is
   merged must be consistent with any other [@inline] attribute(s) on the
   functor(s) being merged with.  Such an attribute will be placed on the
   resulting merged functor. *)

let merge_inline_attributes attr1 attr2 loc =
  match Lambda.merge_inline_attributes attr1 attr2 with
  | Some attr -> attr
  | None -> raise (Error (to_location loc, Conflicting_inline_attributes))

let merge_functors ~scopes mexp coercion root_path =
  let rec merge ~scopes mexp coercion path acc inline_attribute =
    let finished = acc, mexp, path, coercion, inline_attribute in
    match mexp.mod_desc with
    | Tmod_functor (Plain, param, body) ->
      let inline_attribute' =
        Translattribute.get_inline_attribute mexp.mod_attributes
      in
      let arg_coercion, res_coercion =
        match coercion with
        | Tcoerce_none -> Tcoerce_none, Tcoerce_none
        | Tcoerce_functor (_, arg_coercion, res_coercion) ->
          arg_coercion, res_coercion
        | _ -> fatal_error "Translmod.merge_functors: bad coercion"
      in
      let loc = of_location ~scopes mexp.mod_loc in
      let path, param =
        match param with
        | Unit -> None, Ident.create_local "*"
        | Named (None, _, _) ->
          let id = Ident.create_local "_" in
          functor_path path id, id
        | Named (Some id, _, _) -> functor_path path id, id
      in
      let inline_attribute =
        merge_inline_attributes inline_attribute inline_attribute' loc
      in
      merge ~scopes body res_coercion path ((param, loc, arg_coercion) :: acc)
        inline_attribute
    | _ -> finished
  in
  merge ~scopes mexp coercion root_path [] Default_inline

let macro_captured_root_set ~ctx ~scopes vb =
  let ctx = { ctx with world = Compile_world } in
  let captured = Translcore.captured_variables ~ctx ~scopes vb.vb_expr in
  Ident.Set.union captured.quoted captured.environments

let macro_captured_roots ~ctx ~scopes vb =
  Ident.Set.elements (macro_captured_root_set ~ctx ~scopes vb)

let check_static_quotes ~ctx ~scopes vb =
  match
    Ident.Set.choose_opt
      (Translcore.captured_variables ~ctx ~scopes vb.vb_expr).quoted
  with
  | None -> ()
  | Some id -> raise (Error (vb.vb_loc, Static_quotes_local id))

let macro_bound_id vb =
  match let_bound_idents [vb] with
  | [id] -> id
  | _ -> Misc.fatal_error "Translmod: a macro binds other than one name"

let macro_group_captured_roots ~ctx ~scopes pat_expr_list =
  let members =
    List.fold_left (fun s vb -> Ident.Set.add (macro_bound_id vb) s)
      Ident.Set.empty pat_expr_list
  in
  List.fold_left
    (fun s vb -> Ident.Set.union s (macro_captured_root_set ~ctx ~scopes vb))
    Ident.Set.empty pat_expr_list
  |> (fun s -> Ident.Set.diff s members)
  |> Ident.Set.elements

let add_macro_env_param env_param = function
  | Lfunction lf ->
      begin match lf.kind with
      | Curried -> ()
      | Tupled ->
          Misc.fatal_error
            "Translmod: a macro's compile-time function is tupled"
      end;
      lfunction ~kind:lf.kind ~params:((env_param, Pgenval) :: lf.params)
        ~return:lf.return ~body:lf.body ~attr:lf.attr ~loc:lf.loc
  | _ -> Misc.fatal_error "Translmod: a macro is not a function"

let macro_env_of_roots roots =
  Lprim (Pmakeblock (0, Immutable, None),
         List.map (fun h -> Lvar h) roots, Loc_unknown)

let macro_env_slots ~ctx ~scopes rec_flag pat_expr_list body =
  let env_of_roots = macro_env_of_roots in
  match rec_flag with
  | Nonrecursive ->
      List.fold_right
        (fun vb body ->
           Llet (Strict, Pgenval, macro_bound_id vb,
                 env_of_roots (macro_captured_roots ~ctx ~scopes vb), body))
        pat_expr_list body
  | Recursive ->
      let roots = macro_group_captured_roots ~ctx ~scopes pat_expr_list in
      match pat_expr_list with
      | [] -> assert false
      | first_vb :: rest ->
          let first = macro_bound_id first_vb in
          Llet (Strict, Pgenval, first, env_of_roots roots,
                List.fold_right
                  (fun vb body ->
                     Llet (Alias, Pgenval, macro_bound_id vb,
                           Lvar first, body))
                  rest body)

let transl_macro_group_functions ~ctx ~scopes rec_flag pat_expr_list =
  let group =
    List.fold_left (fun s vb -> Ident.Set.add (macro_bound_id vb) s)
      Ident.Set.empty pat_expr_list
  in
  let group_index =
    match rec_flag with
    | Recursive ->
        Some (List.mapi (fun i h -> (h, i))
                (macro_group_captured_roots ~ctx ~scopes pat_expr_list))
    | Nonrecursive -> None
  in
  List.iter (fun vb -> Translcore.check_no_objects vb.vb_expr)
    pat_expr_list;
  List.map (fun vb ->
    let id = macro_bound_id vb in
    let me_index =
      match group_index with
      | Some index -> index
      | None ->
          List.mapi (fun i h -> (h, i)) (macro_captured_roots ~ctx ~scopes vb)
    in
    let me_param = Ident.create_local "macro_env" in
    let fn =
      let macro_env =
        Some { Translcore.me_param; me_index; me_group = group }
      in
      transl_exp ~ctx:{ ctx with macro_env } ~scopes vb.vb_expr
    in
    (id, add_macro_env_param me_param (Translquote.remove_events fn)))
    pat_expr_list

let rec template_definition me =
  match me.Typedtree.mod_desc with
  | Tmod_functor (Template, _, _) -> Some (me, Tcoerce_none)
  | Tmod_constraint (inner, _, _, cc) ->
      Option.map (fun (t, cc') -> (t, compose_coercions cc cc'))
        (template_definition inner)
  | _ -> None

let check_template_body (body : Typedtree.module_expr) =
  let expr _iter (e : Typedtree.expression) =
    Translcore.check_no_objects ~anywhere:true e
  in
  let structure_item iter (it : Typedtree.structure_item) =
    (match it.str_desc with
     | Tstr_class _ ->
         raise (Error (it.str_loc, Template_restriction
           "Classes are not yet supported in a template body."))
     | _ -> ());
    Tast_iterator.default_iterator.structure_item iter it
  in
  let iter =
    { Tast_iterator.default_iterator with expr; structure_item }
  in
  iter.module_expr iter body

type template_translation =
  { tt_roots : Ident.t list;
    tt_function : unit -> lambda }

let template_application_idents ctx m_id =
  let st = ctx.unit_state in
  match Ident.Map.find_opt m_id st.template_applications with
  | Some p -> p
  | None ->
      let p = { ta_mcode = Ident.create_local "*tapp*";
                ta_arg = Ident.create_local "*targ*";
                ta_funct = Ident.create_local "*tfunct*" } in
      st.template_applications <-
        Ident.Map.add m_id p st.template_applications;
      p

let template_application_slot ctx m_id =
  (template_application_idents ctx m_id).ta_mcode

let template_application_hole ctx m_id loc =
  Lsplice
    { sp_code =
        Lapply { ap_func = Lvar (template_application_slot ctx m_id);
                 ap_args = [ lambda_unit ];
                 ap_loc = Loc_unknown; ap_tailcall = Default_tailcall;
                 ap_inlined = Default_inline;
                 ap_specialised = Default_specialise };
      sp_args = [];
      sp_loc = loc }

let with_template_apps ctx template_apps_mode f =
  f { ctx with template_apps_mode }

let with_template_body_apps ctx template_body_apps f =
  f { ctx with template_body_apps }

let with_template_body_pending_chain ctx template_body_pending_chain f =
  f { ctx with template_body_pending_chain }

let rec template_application_parts me =
  match me.Typedtree.mod_desc with
  | Tmod_apply (Template_application _, funct, arg, ccarg) ->
      Some (funct, Some (arg, ccarg))
  | Tmod_apply_unit (Template_application _, funct) -> Some (funct, None)
  | Tmod_constraint (inner, _, _, _) -> template_application_parts inner
  | _ -> None

let template_application_rescc ~ctx me =
  let rec rescc me =
    match me.Typedtree.mod_desc with
    | Tmod_constraint (inner, _, _, cc) -> compose_coercions cc (rescc inner)
    | _ -> Tcoerce_none
  and application me =
    match me.Typedtree.mod_desc with
    | Tmod_constraint (inner, _, _, _) -> application inner
    | _ -> me
  in
  let app = application me in
  compile_time_coercion ~ctx app.mod_env app.mod_type (rescc me)

let application_binding ?id ~loc mexp : Typedtree.module_binding =
  { mb_id = id;
    mb_name = { txt = None; loc };
    mb_uid = Shape.Uid.internal_not_actually_unique;
    mb_presence = Mp_present;
    mb_expr = mexp;
    mb_attributes = [];
    mb_loc = loc }

let template_application_items (item : Typedtree.structure_item) =
  match item.str_desc with
  | Tstr_include incl when template_application_parts incl.incl_mod <> None ->
      Some (incl.incl_loc, incl.incl_mod, incl.incl_type)
  | Tstr_open od when template_application_parts od.open_expr <> None ->
      Some (od.open_loc, od.open_expr, od.open_bound_items)
  | _ -> None

let rec module_expr_path me =
  match me.Typedtree.mod_desc with
  | Tmod_ident (p, _) -> Some p
  | Tmod_constraint (m, _, _, _) -> module_expr_path m
  | _ -> None

let is_module_path me = module_expr_path me <> None

let is_mixed_module_type env mty = Mtype.has_macro_components env mty

let binds_at_compile_time ?expand_aliases (me : Typedtree.module_expr) =
  Mtype.has_macro_components ?expand_aliases me.mod_env me.mod_type
  || Typemod.has_compile_time_bindings ?expand_aliases me

let functor_result_coercion = function
  | Tcoerce_functor (_, _, cc_res) -> cc_res
  | cc -> cc

let rec is_plain_functor me =
  match me.Typedtree.mod_desc with
  | Tmod_functor (Plain, _, _) -> true
  | Tmod_constraint (m, _, _, _) -> is_plain_functor m
  | _ -> false

let rec is_plain_application me =
  match me.Typedtree.mod_desc with
  | Tmod_apply (Plain_application, _, _, _)
  | Tmod_apply_unit (Plain_application, _) -> true
  | Tmod_constraint (m, _, _, _) -> is_plain_application m
  | _ -> false

let rec has_template_applications str =
  List.exists item_has_template_application str.str_items

and item_has_template_application item =
  match item.Typedtree.str_desc with
  | Tstr_module mb -> module_has_template_application mb.mb_expr
  | Tstr_recmodule mbs ->
      List.exists (fun mb -> module_has_template_application mb.mb_expr) mbs
  | Tstr_include incl -> module_has_template_application incl.incl_mod
  | Tstr_open od -> module_has_template_application od.open_expr
  | _ -> false

and module_has_template_application mexp =
  match mexp.Typedtree.mod_desc with
  | Tmod_apply (Template_application _, _, _, _)
  | Tmod_apply_unit (Template_application _, _) -> true
  | Tmod_structure str -> has_template_applications str
  | Tmod_constraint (m, _, _, _) -> module_has_template_application m
  | Tmod_functor (_, _, body) -> module_has_template_application body
  | Tmod_apply (Plain_application, funct, arg, _) ->
      module_has_template_application funct
      || module_has_template_application arg
  | Tmod_apply_unit (Plain_application, funct) ->
      module_has_template_application funct
  | _ -> false

let making_component_calls ctx =
  in_compile_world ctx
  && Option.is_none ctx.template_body_apps
  && (ctx.template_apps_mode = Tapps_items
      || ctx.template_apps_mode = Tapps_plain_body)

let needs_compile_walk ctx me =
  binds_at_compile_time me
  || ((making_component_calls ctx || Option.is_some ctx.template_body_apps)
      && module_has_template_application me)

let literal_argument_compile_parts (arg : Typedtree.module_expr) =
  let found = ref false in
  let expr iter (e : Typedtree.expression) =
    (match e.exp_desc with
     | Texp_splice { spl_top_level = true; _ } -> found := true
     | _ -> ());
    if not !found then Tast_iterator.default_iterator.expr iter e
  in
  let module_expr iter (me : Typedtree.module_expr) =
    (match me.mod_desc with
     | Tmod_apply (Template_application _, _, _, _)
     | Tmod_apply_unit (Template_application _, _) ->
         found := true
     | _ -> ());
    if not !found then Tast_iterator.default_iterator.module_expr iter me
  in
  let iter = { Tast_iterator.default_iterator with expr; module_expr } in
  iter.module_expr iter arg;
  !found

let rec application_node (me : Typedtree.module_expr) =
  match me.mod_desc with
  | Tmod_constraint (m, _, _, _) when template_application_parts m <> None ->
      application_node m
  | _ -> me

let application_id me =
  match (application_node me).mod_desc with
  | Tmod_apply (Template_application id, _, _, _)
  | Tmod_apply_unit (Template_application id, _) -> id
  | _ -> fatal_error "Translmod.application_id"

let template_application_shape mb =
  let funct, argopt =
    Option.get (template_application_parts mb.Typedtree.mb_expr)
  in
  let m_id =
    match mb.mb_id with
    | Some id -> id
    | None -> application_id mb.Typedtree.mb_expr
  in
  (m_id, funct, argopt)

let rec hoisted_applications ~ctx (me : Typedtree.module_expr) =
  if template_application_parts me <> None then begin
    let id = application_id me in
    let st = ctx.unit_state in
    st.hidden_application_binders <-
      Ident.Set.add id st.hidden_application_binders;
    let lid = Location.mknoloc (Longident.Lident (Ident.name id)) in
    [ (me.mod_loc, me) ],
    { me with mod_desc = Tmod_ident (Path.Pident id, lid) }
  end else
    match me.mod_desc with
    | Tmod_apply (Plain_application, funct, arg, cc) ->
        let apps_f, funct = hoisted_applications ~ctx funct in
        let apps_a, arg = hoisted_applications ~ctx arg in
        apps_f @ apps_a,
        { me with mod_desc = Tmod_apply (Plain_application, funct, arg, cc) }
    | Tmod_apply_unit (Plain_application, funct) ->
        let apps, funct = hoisted_applications ~ctx funct in
        apps, { me with mod_desc = Tmod_apply_unit (Plain_application, funct) }
    | Tmod_constraint (m, mty, c, cc) ->
        let apps, m = hoisted_applications ~ctx m in
        apps, { me with mod_desc = Tmod_constraint (m, mty, c, cc) }
    | _ -> [], me

let hoistable_item ~ctx (item : Typedtree.structure_item) =
  let hoist me k =
    if template_application_parts me <> None then None
    else
      match hoisted_applications ~ctx me with
      | [], _ -> None
      | apps, me -> Some (apps, { item with str_desc = k me })
  in
  match item.str_desc with
  | Tstr_module mb ->
      hoist mb.mb_expr (fun me -> Tstr_module { mb with mb_expr = me })
  | Tstr_include incl ->
      hoist incl.incl_mod
        (fun me -> Tstr_include { incl with incl_mod = me })
  | Tstr_open od ->
      hoist od.open_expr (fun me -> Tstr_open { od with open_expr = me })
  | _ -> None

let template_application_mode_check ~ctx ~loc =
  match ctx.template_apps_mode with
  | Tapps_items | Tapps_plain_body -> ()
  | Tapps_template_body | Tapps_template_plain_body ->
      raise (Error (loc, Template_restriction
        "A template cannot be applied at this point inside \
         another template's body."))
  | Tapps_inactive ->
      raise (Error (loc, Template_restriction
        "A template can only be applied where the compiler \
         evaluates compile-time code: at the top level of a module, or \
         inside another template's body."))

let template_application_checks ~ctx mb =
  template_application_mode_check ~ctx ~loc:mb.Typedtree.mb_loc;
  template_application_shape mb

let template_body_item ctx =
  in_compile_world ctx && Option.is_some ctx.template_body_apps
  && ctx.template_apps_mode <> Tapps_template_plain_body

let splice_report_at ~ctx loc =
  match ctx.template_splice_report with
  | Some report -> report loc
  | None ->
      Misc.fatal_error "Translmod: a template application with no reporting"

let rebind_fields ~scopes ~loc ~block ids fields next =
  let rec go pos fields = function
    | [] -> next fields
    | id :: ids ->
        Llet (Alias, Pgenval, id,
              Lprim (Pfield (pos, Pointer, Mutable), [Lvar block],
                     of_location ~scopes loc),
              go (pos + 1) (id :: fields) ids)
  in
  go 0 fields ids

let item_binds_at_compile_time ?expand_aliases (item : Typedtree.structure_item)
  =
  let binds me = binds_at_compile_time ?expand_aliases me in
  match item.str_desc with
  | Tstr_value (_, (Macro | Static), _) -> true
  | Tstr_typext tyext ->
      List.exists (fun ext -> ext.ext_type.ext_static) tyext.tyext_constructors
  | Tstr_exception ext -> ext.tyexn_constructor.ext_type.ext_static
  | Tstr_module { mb_presence = Mp_absent; _ } ->
      false
  | Tstr_module mb -> binds mb.mb_expr
  | Tstr_recmodule mbs -> List.exists (fun mb -> binds mb.mb_expr) mbs
  | Tstr_include incl -> binds_at_compile_time incl.incl_mod
  | Tstr_open od -> binds od.open_expr
  | Tstr_value (_, Value, _) | Tstr_eval _ | Tstr_primitive _ | Tstr_type _
  | Tstr_modtype _ | Tstr_class _ | Tstr_class_type _ | Tstr_attribute _ ->
      false

let item_in_compile_time_part ?expand_aliases item =
  item_binds_at_compile_time ?expand_aliases item
  || item_has_template_application item

let has_compile_time_part str =
  List.exists (item_in_compile_time_part ~expand_aliases:false)
    str.str_items

let item_bound_idents (item : Typedtree.structure_item) =
  match item.str_desc with
  | Tstr_value (_, _, vbs) -> let_bound_idents vbs
  | Tstr_typext tyext ->
      List.map (fun ext -> ext.ext_id) tyext.tyext_constructors
  | Tstr_exception ext -> [ext.tyexn_constructor.ext_id]
  | Tstr_module { mb_presence = Mp_present; mb_id; _ } -> Option.to_list mb_id
  | Tstr_recmodule mbs -> List.filter_map (fun mb -> mb.mb_id) mbs
  | Tstr_class cls -> List.map (fun (ci, _) -> ci.ci_id_class) cls
  | Tstr_include incl -> bound_value_identifiers incl.incl_type
  | Tstr_open od -> bound_value_identifiers od.open_bound_items
  | Tstr_module { mb_presence = Mp_absent; _ } | Tstr_eval _
  | Tstr_primitive _ | Tstr_type _ | Tstr_modtype _ | Tstr_class_type _
  | Tstr_attribute _ -> []

let dummy_slots ids next fields =
  let body = next (List.rev_append ids fields) in
  List.fold_right
    (fun id body -> Llet (Alias, Pgenval, id, Lconst const_unit, body))
    ids body

let rebind_compile_time_fields env sg ~block ids fields next =
  let at_compile_time =
    List.filter_map
      (function
        | Types.Sig_value (id, vd, _)
          when Types.val_serving_level vd < 0 -> Some id
        | Types.Sig_typext (id, ext, _, _) when ext.ext_static -> Some id
        | Types.Sig_module (id, _, md, _, _)
          when Mtype.has_macro_components env md.md_type -> Some id
        | _ -> None)
      sg
    |> Ident.Set.of_list
  in
  let rec rebind pos fields = function
    | [] -> next fields
    | id :: rest when Ident.Set.mem id at_compile_time ->
        Llet (Strict, Pgenval, id,
              Lprim (Pfield (pos, Pointer, Mutable), [Lvar block],
                     Loc_unknown),
              rebind (pos + 1) (id :: fields) rest)
    | id :: rest ->
        Llet (Alias, Pgenval, id, Lconst const_unit,
              rebind (pos + 1) (id :: fields) rest)
  in
  rebind 0 fields ids

let static_unit_suffix = "$static"

let toplevel_unit_globals id =
  if Env.is_compile_time_library_unit (Ident.name id)
  then Ident.create_persistent (Ident.name id ^ static_unit_suffix)
  else id

let hole_function params code =
  let params =
    match params with
    | [] -> [ Ident.create_local "*unit*" ]
    | _ -> params
  in
  lfunction ~kind:Curried ~params:(List.map (fun v -> (v, Pgenval)) params)
    ~return:Pgenval ~body:code ~attr:default_function_attribute
    ~loc:Loc_unknown

let hole h variables =
  let sp_code =
    match variables with
    | [] ->
        Lapply { ap_func = Lvar h; ap_args = [ lambda_unit ];
                 ap_loc = Loc_unknown; ap_tailcall = Default_tailcall;
                 ap_inlined = Default_inline;
                 ap_specialised = Default_specialise }
    | _ -> Lvar h
  in
  { sp_code; sp_args = variables; sp_loc = Loc_unknown }

let with_splice_thunks ~ctx ~scopes ?(report = fun _ code -> code)
      translate =
  let pending_splices = ref [] in
  let splice_thunk ctx spl_exp =
    protect_refs [R (Clflags.native_code, false)] @@ fun () ->
    in_world ctx Compile_world @@ fun ctx ->
    Translcore.check_no_objects spl_exp;
    let captured = Translcore.captured_variables ~ctx ~scopes spl_exp in
    let roots = Ident.Set.union captured.quoted captured.environments in
    let originals, fresh_vars, code =
      Translquote.transl_close_function Location.none roots
        (fun closing ->
           Translcore.transl_exp ~ctx:{ ctx with closing } ~scopes spl_exp)
    in
    let code = report spl_exp.exp_loc code in
    let h = Ident.create_local "*splice*" in
    pending_splices :=
      (spl_exp.exp_loc, h, hole_function fresh_vars code) :: !pending_splices;
    hole h originals
  in
  let run_time = translate { ctx with splice_source = Some splice_thunk } in
  let bind_thunks ?(others = []) body =
    let position ((loc : Location.t), _, _) = loc.loc_start.pos_cnum in
    List.fold_right
      (fun (_, h, code) body -> Llet (Strict, Pgenval, h, code, body))
      (List.stable_sort (fun f f' -> Int.compare (position f) (position f'))
         (List.rev_append !pending_splices (List.rev others)))
      body
  in
  run_time, bind_thunks

let rec compile_functor ~ctx ~scopes mexp coercion root_path loc =
  let functor_params_rev, body, body_path, res_coercion, inline_attribute =
    merge_functors ~scopes mexp coercion root_path
  in
  assert (List.length functor_params_rev >= 1);  (* cf. [transl_module] *)
  let params, body =
    List.fold_left (fun (params, body) (param, loc, arg_coercion) ->
        let param' = Ident.rename param in
        let arg = apply_coercion ~ctx loc Alias arg_coercion (Lvar param') in
        let params = (param', Pgenval) :: params in
        let body = Llet (Alias, Pgenval, param, arg, body) in
        params, body)
      ([], with_body_root_applications ~ctx ~scopes body (fun body ->
             transl_module ~ctx ~scopes res_coercion body_path body))
      functor_params_rev
  in
  lfunction
    ~kind:Curried
    ~params
    ~return:Pgenval
    ~attr:{
      inline = inline_attribute;
      specialise = Default_specialise;
      local = Default_local;
      poll = Default_poll;
      is_a_functor = true;
      stub = false;
      tmc_candidate = false;
      may_fuse_arity = true;
    }
    ~loc
    ~body

(* Compile a module expression *)

and transl_module ~ctx ~scopes cc rootpath mexp =
  let loc = of_location ~scopes mexp.mod_loc in
  match mexp.mod_desc with
  | Tmod_ident (path,_) ->
      apply_coercion ~ctx loc Strict cc
        (transl_module_path ~ctx loc mexp.mod_env path)
  | Tmod_structure str ->
      transl_struct ~ctx ~scopes loc [] cc rootpath str
  | Tmod_functor (Template, _, _) ->
      apply_coercion ~ctx loc Strict cc
        (transl_template_definition ~ctx ~scopes ~loc:mexp.mod_loc None mexp)
  | Tmod_apply (Template_application _, _, _, _)
  | Tmod_apply_unit (Template_application _, _)
    when Option.is_none ctx.template_body_apps
         && ctx.template_apps_mode = Tapps_plain_body ->
      let m_id = application_id mexp in
      let funct, argopt = Option.get (template_application_parts mexp) in
      transl_application_binding ~ctx ~scopes ~loc:mexp.mod_loc ~rescc:cc
        ~mixed_result:(Mtype.has_macro_components mexp.mod_env mexp.mod_type)
        m_id funct argopt ~dummies:[] []
        (fun _ -> Lconst const_unit) (fun () -> Lvar m_id)
  | Tmod_apply (Template_application _, _, _, _)
  | Tmod_apply_unit (Template_application _, _) ->
      fatal_error "Translmod.transl_module: template application"
  | (Tmod_functor (Plain, _, _) | Tmod_apply (Plain_application, _, _, _)
    | Tmod_apply_unit (Plain_application, _))
    when in_compile_world ctx && binds_at_compile_time mexp ->
      transl_module_hoisted ~ctx ~scopes cc rootpath mexp Fun.id
  | Tmod_functor _ ->
      let mode =
        match ctx.template_body_apps, ctx.template_apps_mode with
        | Some _, _ -> Tapps_template_plain_body
        | None, Tapps_inactive -> Tapps_inactive
        | None, _ -> Tapps_plain_body
      in
      with_template_apps ctx mode @@ fun ctx ->
      oo_wrap mexp.mod_env true (fun () ->
        compile_functor ~ctx ~scopes mexp cc rootpath loc) ()
  | Tmod_apply(_, funct, arg, ccarg) ->
      let translated_arg = transl_module ~ctx ~scopes ccarg None arg in
      transl_apply ~ctx ~scopes ~loc ~cc mexp.mod_env funct translated_arg
  | Tmod_apply_unit (_, funct) ->
      transl_apply ~ctx ~scopes ~loc ~cc mexp.mod_env funct lambda_unit
  | Tmod_constraint(arg, _, _, ccarg) ->
      let cc =
        compile_time_coercion ~ctx arg.mod_env arg.mod_type
          (compose_coercions cc ccarg)
      in
      transl_module ~ctx ~scopes cc rootpath arg
  | Tmod_unpack(arg, _) ->
      apply_coercion ~ctx loc Strict cc (Translcore.transl_exp ~ctx ~scopes arg)

and transl_apply ~ctx ~scopes ~loc ~cc mod_env funct translated_arg =
  let inlined_attribute =
    Translattribute.get_inlined_attribute_on_module funct
  in
  oo_wrap mod_env true
    (apply_coercion ~ctx loc Strict cc)
    (Lapply{
       ap_loc=loc;
       ap_func=transl_module ~ctx ~scopes Tcoerce_none None funct;
       ap_args=[translated_arg];
       ap_tailcall=Default_tailcall;
       ap_inlined=inlined_attribute;
       ap_specialised=Default_specialise})

and transl_struct ?cont ~ctx ~scopes loc fields cc rootpath
      {str_final_env; str_items; _} =
  transl_structure ?cont ~ctx ~scopes loc fields cc rootpath str_final_env
    str_items

(* The function  transl_structure is called by  the bytecode compiler.
   Some effort is made to compile in top to bottom order, in order to display
   warning by increasing locations. *)
and transl_structure ?cont ~ctx ~scopes loc fields cc rootpath final_env =
  function
    [] ->
      let body =
        match cc with
          Tcoerce_none ->
            Lprim(Pmakeblock(0, Immutable, None),
                  List.map (fun id -> Lvar id) (List.rev fields), loc)
        | Tcoerce_structure(pos_cc_list, id_pos_list) ->
                (* Do not ignore id_pos_list ! *)
            (*Format.eprintf "%a@.@[" Includemod.print_coercion cc;
            List.iter (fun l -> Format.eprintf "%a@ " Ident.print l)
              fields;
            Format.eprintf "@]@.";*)
            let v = Array.of_list (List.rev fields) in
            let get_field pos =
              if pos < 0 then lambda_unit
              else Lvar v.(pos)
            in
            let ids = List.fold_right Ident.Set.add fields Ident.Set.empty in
            let lam =
              Lprim(Pmakeblock(0, Immutable, None),
                  List.map
                    (fun (pos, cc) ->
                      match cc with
                        Tcoerce_primitive p ->
                          Translprim.transl_primitive
                            (of_location ~scopes p.pc_loc)
                            p.pc_desc p.pc_env p.pc_type None
                      | _ -> apply_coercion ~ctx loc Strict cc (get_field pos))
                    pos_cc_list, loc)
            and id_pos_list =
              List.filter (fun (id,_,_) -> not (Ident.Set.mem id ids))
                id_pos_list
            in
            wrap_id_pos_list ~ctx loc id_pos_list get_field lam
        | _ ->
            fatal_error "Translmod.transl_structure"
      in
      (* This debugging event provides information regarding the structure
         items. It is ignored by the OCaml debugger but is used by
         Js_of_ocaml to preserve variable names. *)
      let body =
        if !Clflags.debug && not !Clflags.native_code then
          Levent(body,
                 {lev_loc = loc;
                  lev_kind = Lev_pseudo;
                  lev_repr = None;
                  lev_env = final_env})
        else
          body
      in
      (match cont with Some k -> k body | None -> body)
  | item :: rem ->
      transl_struct_item ~ctx ~scopes fields rootpath item
        (fun fields ->
           transl_structure ?cont ~ctx ~scopes loc fields cc rootpath final_env
             rem)

and is_literal_structure me =
  match me.mod_desc with
  | Tmod_structure _ -> true
  | Tmod_constraint (me, _, _, _) -> is_literal_structure me
  | _ -> false

and transl_module_hoisted ~ctx ~scopes cc rootpath me k =
  match me.mod_desc with
  | Tmod_structure str ->
      transl_struct ~cont:k ~ctx ~scopes Loc_unknown [] cc rootpath str
  | Tmod_functor (Plain, _, fbody)
    when in_compile_world ctx
         && (binds_at_compile_time me
             || (making_component_calls ctx
                 && module_has_template_application me)) ->
      with_template_apps ctx Tapps_plain_body @@ fun ctx ->
      with_body_root_applications ~ctx ~scopes fbody @@ fun fbody ->
      transl_module_hoisted ~ctx ~scopes (functor_result_coercion cc)
        rootpath fbody k
  | Tmod_constraint (me', _, _, ccarg) ->
      let cc =
        compile_time_coercion ~ctx me'.mod_env me'.mod_type
          (compose_coercions cc ccarg)
      in
      transl_module_hoisted ~ctx ~scopes cc rootpath me' k
  | Tmod_apply (Plain_application, funct, arg, _) when in_compile_world ctx ->
      compile_time_operand ~ctx ~scopes funct (fun funct_value ->
        compile_time_operand ~ctx ~scopes arg (fun _ ->
          k (compile_time_application ~ctx cc me funct funct_value)))
  | Tmod_apply_unit (Plain_application, funct) when in_compile_world ctx ->
      compile_time_operand ~ctx ~scopes funct (fun funct_value ->
        k (compile_time_application ~ctx cc me funct funct_value))
  | _ -> k (transl_module ~ctx ~scopes cc rootpath me)

and compile_time_operand ~ctx ~scopes me k =
  if needs_compile_walk ctx me
  then transl_module_hoisted ~ctx ~scopes Tcoerce_none None me k
  else k (Lconst const_unit)

and compile_time_application ~ctx cc me funct funct_value =
  if is_mixed_module_type funct.mod_env funct.mod_type
  then
    apply_coercion ~ctx (of_location ~scopes:empty_scopes me.mod_loc) Strict
      cc funct_value
  else Lconst const_unit

and transl_template_body ~ctx ~scopes ~loc param body =
  check_template_body body;
  let report_param = Ident.create_local "*report*" in
  let report loc code =
    Lapply { ap_func = Lvar report_param;
             ap_args =
               [ Translquote.const (loc : Location.t);
                 Lambda.thunk (Ident.create_local "*splice*")
                   (Translquote.remove_events code) ];
             ap_loc = Loc_unknown; ap_tailcall = Default_tailcall;
             ap_inlined = Default_inline;
             ap_specialised = Default_specialise }
  in
  let apps = ref ([] : template_body_app list) in
  let frag, bind_splice_thunks =
    with_splice_thunks ~ctx ~scopes ~report @@ fun ctx ->
    in_world ctx Run_world @@ fun ctx ->
    with_template_apps ctx Tapps_template_body @@ fun ctx ->
    with_template_body_apps ctx (Some apps) @@ fun ctx ->
    with_body_root_applications ~ctx ~scopes body @@ fun body ->
    transl_module ~ctx ~scopes Tcoerce_none None body
  in
  let bind_application_functions body =
    List.fold_left
      (fun body a ->
         let fragment =
           Lapply { ap_func = Lprim (Pfield (1, Pointer, Immutable),
                                     [Lvar a.tba_pair], Loc_unknown);
                    ap_args =
                      [ Lvar report_param; Translquote.closed a.tba_env ];
                    ap_loc = Loc_unknown; ap_tailcall = Default_tailcall;
                    ap_inlined = Default_inline;
                    ap_specialised = Default_specialise }
         in
         Llet (Strict, Pgenval, a.tba_hole,
               hole_function a.tba_env_params fragment, body))
      body !apps
  in
  let roots =
    Ident.Set.elements
      (Ident.Set.remove param
         (Ident.Set.filter (fun r -> not (Ident.global r))
            (free_variables frag)))
  in
  let env_param = Ident.create_local "*envcode*" in
  let frag =
    let field i lam =
      Lprim (Pfield (i, Pointer, Immutable), [lam], Loc_unknown) in
    let pair = Ident.create_local "*tenv*" in
    let env = field 0 (Lvar pair) in
    Llet (Strict, Pgenval, pair, lsplice (field 0 (Lvar env_param)),
          Llet (Alias, Pgenval, param, field 1 (Lvar pair),
                List.fold_right
                  (fun (i, r) body ->
                     Llet (Alias, Pgenval, r, field i env, body))
                  (List.mapi (fun i r -> (i, r)) roots) frag))
  in
  let component () =
    let dyn_fn =
      lfunction ~kind:Curried
        ~params:[ (report_param, Pgenval); (env_param, Pgenval) ]
        ~return:Pgenval
        ~body:
          (bind_splice_thunks
             (bind_application_functions (Translquote.module_builder frag)))
        ~attr:default_function_attribute ~loc:Loc_unknown
    in
    let assemble record_block =
      let rec_id = Ident.create_local "*record*" in
      let dyn_id = Ident.create_local "*dyn*" in
      Llet (Strict, Pgenval, rec_id, record_block,
            Llet (Strict, Pgenval, dyn_id, dyn_fn,
                  Lprim (Pmakeblock (0, Immutable, None),
                         [Lvar rec_id; Lvar dyn_id], Loc_unknown)))
    in
    let pending_chain = ref ([] : (lambda -> lambda) list) in
    let inner_pair =
      protect_refs [R (Clflags.native_code, false)] @@ fun () ->
      in_world ctx Compile_world @@ fun ctx ->
      with_template_apps ctx Tapps_template_body @@ fun ctx ->
      with_template_body_apps ctx (Some apps) @@ fun ctx ->
      with_template_body_pending_chain ctx (Some pending_chain) @@ fun ctx ->
      with_body_root_applications ~ctx ~scopes body @@ fun body ->
      compile_time_operand ~ctx ~scopes body (fun block ->
        assemble
          (if Mtype.has_macro_components body.mod_env body.mod_type
           then block
           else Lconst const_unit))
    in
    let inner_pair =
      List.fold_left (fun acc wrap -> wrap acc) inner_pair !pending_chain
    in
    let xm = Ident.create_local "*xmacros*" in
    Lambda.subst (fun _ _ env -> env) (Ident.Map.singleton param (Lvar xm))
      (lfunction ~kind:Curried ~params:[ (xm, Pgenval) ]
         ~return:Pgenval ~body:inner_pair ~attr:default_function_attribute
         ~loc:(of_location ~scopes loc))
  in
  { tt_roots = roots; tt_function = component }

and transl_template_definition ~ctx ~scopes ~loc id me =
  let template, cc = Option.get (template_definition me) in
  let param, fbody =
    match template.mod_desc with
    | Tmod_functor (Template, Named (Some x, _, _), fbody) -> x, fbody
    | Tmod_functor (Template, (Named (None, _, _) | Unit), fbody) ->
        Ident.create_local "*X*", fbody
    | _ -> fatal_error "Translmod.transl_template_definition"
  in
  let subscopes = match id with
    | None -> scopes
    | Some id -> enter_module_definition ~scopes id in
  let tt =
    let translate () =
      transl_template_body ~ctx ~scopes:subscopes ~loc param fbody
    in
    if in_run_world ctx then Warnings.without_warnings translate
    else translate ()
  in
  apply_coercion ~ctx (of_location ~scopes loc) Strict cc
    (if in_run_world ctx then macro_env_of_roots tt.tt_roots
     else tt.tt_function ())

and nested_application_binding ~ctx ~scopes ~transform id mexp inner =
  let funct, argopt = Option.get (template_application_parts mexp) in
  let loc = mexp.Typedtree.mod_loc in
  transl_application_binding ~ctx ~scopes ~transform ~loc
    ~rescc:(template_application_rescc ~ctx mexp)
    ~mixed_result:(Mtype.has_macro_components mexp.mod_env mexp.mod_type)
    id funct argopt ~dummies:[] [] (fun _ -> inner) (fun () -> inner)

and template_argument_root ~ctx ~scopes ?lit m_id
      (arg : Typedtree.module_expr) =
  match lit with
  | Some id -> Lvar id
  | None ->
      if is_module_path arg then
        transl_module ~ctx ~scopes Tcoerce_none None arg
      else Lvar (template_application_idents ctx m_id).ta_arg

and template_functor_root ~ctx ~scopes ?lit m_id
      (funct : Typedtree.module_expr) =
  match lit with
  | Some id -> Lvar id
  | None ->
      if is_module_path funct then
        transl_module ~ctx ~scopes Tcoerce_none None funct
      else Lvar (template_application_idents ctx m_id).ta_funct

and bind_literal_template_functor ~ctx ~scopes ?(transform = Fun.id) m_id
      funct inner =
  if is_module_path funct then inner
  else
    let ta_funct = (template_application_idents ctx m_id).ta_funct in
    if template_application_parts funct <> None then
      nested_application_binding ~ctx ~scopes ~transform ta_funct funct inner
    else
      let scopes = enter_module_definition ~scopes m_id in
      with_hoisted_applications ~ctx ~scopes ~transform funct @@ fun funct ->
      if in_run_world ctx then
        Llet (Strict, Pgenval, ta_funct,
              transform (transl_module ~ctx ~scopes Tcoerce_none None funct),
              inner)
      else
        transl_module_hoisted ~ctx ~scopes Tcoerce_none None funct
          (fun fn -> Llet (Strict, Pgenval, ta_funct, transform fn, inner))

and bind_literal_template_argument ~ctx ~scopes ?(transform = Fun.id) m_id
      argopt inner =
  match argopt with
  | Some (arg, _) when template_application_parts arg <> None ->
      nested_application_binding ~ctx ~scopes ~transform
        (template_application_idents ctx m_id).ta_arg arg inner
  | Some (arg, _) when not (is_module_path arg) ->
      let ta_arg = (template_application_idents ctx m_id).ta_arg in
      with_hoisted_applications ~ctx ~scopes ~transform arg @@ fun arg ->
      if in_compile_world ctx then begin
        if needs_compile_walk ctx arg || literal_argument_compile_parts arg
        then
          transl_module_hoisted ~ctx ~scopes Tcoerce_none None arg
            (fun block ->
               Llet (Strict, Pgenval, ta_arg, transform block, inner))
        else inner
      end
      else
        Llet (Strict, Pgenval, ta_arg,
              transform
                (transl_module ~ctx ~scopes Tcoerce_none None arg),
              inner)
  | _ -> inner

and template_component_call ~ctx ~scopes ~loc ?lit_funct ?lit_arg m_id funct
      argopt =
  let f_component =
    template_functor_root ~ctx ~scopes ?lit:lit_funct m_id funct
  in
  let x_macros =
    match argopt with
    | Some (arg, ccarg)
      when Mtype.has_macro_components arg.mod_env arg.mod_type ->
        apply_coercion ~ctx (of_location ~scopes loc) Strict
          (Includemod.compile_time_record_coercion arg.mod_env arg.mod_type
             ccarg)
          (template_argument_root ~ctx ~scopes ?lit:lit_arg m_id arg)
    | _ -> lambda_unit
  in
  Lapply { ap_func = f_component; ap_args = [ x_macros ];
           ap_loc = of_location ~scopes loc;
           ap_tailcall = Default_tailcall; ap_inlined = Default_inline;
           ap_specialised = Default_specialise }

and template_env_pair_term ~ctx ~scopes ~loc ?lit_funct ?lit_arg m_id funct
      argopt =
  let f_slot = template_functor_root ~ctx ~scopes ?lit:lit_funct m_id funct in
  let arg_block =
    match argopt with
    | Some (arg, ccarg) ->
        apply_coercion ~ctx (of_location ~scopes loc) Strict ccarg
          (template_argument_root ~ctx ~scopes ?lit:lit_arg m_id arg)
    | None -> lambda_unit
  in
  Lprim (Pmakeblock (0, Immutable, None), [f_slot; arg_block],
         Loc_unknown)

and template_env_code ~ctx ~scopes ~loc m_id funct argopt =
  let pair_term =
    in_world ctx Run_world @@ fun ctx ->
    template_env_pair_term ~ctx ~scopes ~loc m_id funct argopt
  in
  let roots =
    Ident.Set.filter (fun r -> not (Ident.global r))
      (free_variables pair_term)
  in
  Translquote.transl_close_quotation Location.none roots
    (Translquote.quote_expression pair_term)

and transl_body_application ~ctx ~scopes ?(hidden = false) acc mb fields next =
  let m_id, funct, argopt = template_application_shape mb in
  let next fields' =
    if mb.Typedtree.mb_id = None then next fields else next fields' in
  let literal_functor lf k =
    let scopes = enter_module_definition ~scopes m_id in
    with_hoisted_applications ~ctx ~scopes funct @@ fun funct ->
    if in_run_world ctx then
      Llet (Strict, Pgenval, lf,
            transl_module ~ctx ~scopes Tcoerce_none None funct, k ())
    else
      transl_module_hoisted ~ctx ~scopes Tcoerce_none None funct
        (fun fn -> Llet (Strict, Pgenval, lf, fn, k ()))
  in
  let arg_expr () = fst (Option.get argopt) in
  let nested_or lit mexp literal k =
    match lit with
    | None -> k ()
    | Some id ->
        let mexp = mexp () in
        if template_application_parts mexp <> None then
          transl_body_application ~ctx ~scopes ~hidden:true acc
            (application_binding ~id ~loc:mexp.Typedtree.mod_loc mexp)
            fields (fun _ -> k ())
        else literal id k
  in
  if in_run_world ctx then begin
    let lit_funct =
      if is_module_path funct then None
      else Some (Ident.create_local "*tbfunct*")
    in
    let lit_arg =
      match argopt with
      | Some (arg, _) when not (is_module_path arg) ->
          Some (Ident.create_local "*tbarg*")
      | _ -> None
    in
    let h = Ident.create_local "*tapphole*" in
    let pair = Ident.create_local "*tapppair*" in
    let pair_term =
      template_env_pair_term ~ctx ~scopes ~loc:mb.Typedtree.mb_loc
        ?lit_funct ?lit_arg m_id funct argopt
    in
    let variables, env_params, env =
      Translquote.transl_close_function Location.none
        (free_variables pair_term)
        (fun closing ->
           Translquote.quote_expression
             (Translquote.close_quoted closing pair_term))
    in
    acc := { tba_m_id = m_id; tba_hole = h; tba_pair = pair;
             tba_env_params = env_params; tba_env = env;
             tba_lit_funct = lit_funct; tba_lit_arg = lit_arg } :: !acc;
    nested_or lit_funct (fun () -> funct) literal_functor
    @@ fun () ->
    nested_or lit_arg arg_expr
      (fun la k ->
         with_hoisted_applications ~ctx ~scopes (arg_expr ()) @@ fun arg ->
         Llet (Strict, Pgenval, la,
               transl_module ~ctx ~scopes Tcoerce_none None arg, k ()))
    @@ fun () ->
    Llet (Strict, Pgenval, m_id,
          apply_coercion ~ctx Loc_unknown Strict
            (template_application_rescc ~ctx mb.Typedtree.mb_expr)
            (Lsplice { (hole h variables) with
                       sp_loc = of_location ~scopes mb.Typedtree.mb_loc }),
          next (m_id :: fields))
  end
  else begin
    let entry =
      match
        List.find_opt (fun a -> Ident.same a.tba_m_id m_id) !acc
      with
      | Some e -> e
      | None ->
          Misc.fatal_error
            "Translmod.transl_body_application: uncollected application"
    in
    let call () =
      template_component_call ~ctx ~scopes ~loc:mb.Typedtree.mb_loc
        ?lit_funct:entry.tba_lit_funct ?lit_arg:entry.tba_lit_arg
        m_id funct argopt
    in
    let record =
      if Mtype.has_macro_components mb.Typedtree.mb_expr.mod_env
           mb.mb_expr.mod_type
      then
        apply_coercion ~ctx Loc_unknown Strict
          (template_application_rescc ~ctx mb.Typedtree.mb_expr)
          (Lprim (Pfield (0, Pointer, Immutable), [Lvar entry.tba_pair],
                  Loc_unknown))
      else Lconst const_unit
    in
    let argument_compile_parts arg =
      binds_at_compile_time arg || literal_argument_compile_parts arg
    in
    if ctx.template_apps_mode = Tapps_template_plain_body then begin
      let pending =
        match ctx.template_body_pending_chain with
        | Some r -> r
        | None ->
            Misc.fatal_error
              "Translmod.transl_body_application: no pending chain"
      in
      let push wrap = pending := wrap :: !pending in
      nested_or entry.tba_lit_funct (fun () -> funct)
        (fun lf k ->
           let placeholder = Ident.create_local "*tlithole*" in
           let wrapped =
             literal_functor lf (fun () -> Lvar placeholder) in
           push (fun inner ->
               Lambda.subst (fun _ _ e -> e)
                 (Ident.Map.singleton placeholder inner) wrapped);
           k ())
      @@ fun () ->
      nested_or entry.tba_lit_arg arg_expr
        (fun la k ->
           with_hoisted_applications ~ctx ~scopes (arg_expr ()) @@ fun arg ->
           if argument_compile_parts arg then begin
             let placeholder = Ident.create_local "*tlithole*" in
             let wrapped =
               transl_module_hoisted ~ctx ~scopes Tcoerce_none None arg
                 (fun block ->
                    Llet (Strict, Pgenval, la, block, Lvar placeholder))
             in
             push (fun inner ->
                 Lambda.subst (fun _ _ e -> e)
                   (Ident.Map.singleton placeholder inner) wrapped)
           end;
           k ())
      @@ fun () ->
      let call = call () in
      push (fun inner -> Llet (Strict, Pgenval, entry.tba_pair, call, inner));
      if hidden then begin
        push (fun inner -> Llet (Strict, Pgenval, m_id, record, inner));
        next (m_id :: fields)
      end else
        Llet (Strict, Pgenval, m_id, record, next (m_id :: fields))
    end else
      nested_or entry.tba_lit_funct (fun () -> funct) literal_functor
      @@ fun () ->
      nested_or entry.tba_lit_arg arg_expr
        (fun la k ->
           with_hoisted_applications ~ctx ~scopes (arg_expr ()) @@ fun arg ->
           if argument_compile_parts arg then
             transl_module_hoisted ~ctx ~scopes Tcoerce_none None arg
               (fun block -> Llet (Strict, Pgenval, la, block, k ()))
           else k ())
      @@ fun () ->
      Llet (Strict, Pgenval, entry.tba_pair, call (),
            Llet (Strict, Pgenval, m_id, record, next (m_id :: fields)))
  end

and transl_application_binding ~ctx ~scopes ?(transform = Fun.id) ~loc ~rescc
      ~mixed_result m_id funct argopt ~dummies fields next inner =
  let coerced lam =
    apply_coercion ~ctx (of_location ~scopes loc) Strict rescc lam
  in
  let bind_literals body =
    bind_literal_template_functor ~ctx ~scopes ~transform m_id funct
      (bind_literal_template_argument ~ctx ~scopes ~transform m_id argopt body)
  in
  if in_run_world ctx then
    bind_literals
      (Llet (Strict, Pgenval, m_id,
             coerced
               (template_application_hole ctx m_id (of_location ~scopes loc)),
             inner ()))
  else
    let pr = Ident.create_local "*tpair*" in
    let field i =
      Lprim (Pfield (i, Pointer, Immutable), [Lvar pr], Loc_unknown)
    in
    let with_fragment body =
      let fragment =
        Lambda.thunk (Ident.create_local "*unit*")
          (Lapply { ap_func = field 1;
                    ap_args =
                      [ splice_report_at ~ctx loc;
                        template_env_code ~ctx ~scopes ~loc m_id funct
                          argopt ];
                    ap_loc = Loc_unknown;
                    ap_tailcall = Default_tailcall;
                    ap_inlined = Default_inline;
                    ap_specialised = Default_specialise })
      in
      ctx.application_fragments :=
        (loc, template_application_slot ctx m_id, fragment)
        :: !(ctx.application_fragments);
      body
    in
    let body =
      if not mixed_result then
        let body = with_fragment (dummy_slots dummies next fields) in
        if dummies = []
        then Llet (Alias, Pgenval, m_id, Lconst const_unit, body)
        else body
      else
        Llet (Strict, Pgenval, m_id, coerced (field 0),
              with_fragment (inner ()))
    in
    bind_literals
      (Llet (Strict, Pgenval, pr,
             template_component_call ~ctx ~scopes ~loc m_id funct argopt, body))

and bind_hidden_applications ~ctx ~scopes ?(transform = Fun.id) apps k =
  List.fold_right
    (fun (loc, app) k () ->
       let id = application_id app in
       match ctx.template_body_apps with
       | Some acc ->
           transl_body_application ~ctx ~scopes ~hidden:true acc
             (application_binding ~id ~loc app) [] (fun _ -> k ())
       | None ->
           template_application_mode_check ~ctx ~loc;
           nested_application_binding ~ctx ~scopes ~transform id app (k ()))
    apps k ()

and with_hoisted_applications ~ctx ~scopes ?transform me k =
  let apps, me = hoisted_applications ~ctx me in
  bind_hidden_applications ~ctx ~scopes ?transform apps (fun () -> k me)

and with_body_root_applications ~ctx ~scopes me k =
  match ctx.template_body_apps with
  | None when not (making_component_calls ctx) -> k me
  | _ -> with_hoisted_applications ~ctx ~scopes me k

and with_item_pending_chain ~ctx k =
  if template_body_item ctx then begin
    let pending = ref ([] : (lambda -> lambda) list) in
    let lam = k { ctx with template_body_pending_chain = Some pending } in
    List.fold_left (fun acc wrap -> wrap acc) lam !pending
  end else k ctx

and transl_struct_item ~ctx ~scopes fields rootpath item next =
  match hoistable_item ~ctx item with
  | Some (apps, item) ->
      bind_hidden_applications ~ctx ~scopes apps
        (fun () -> transl_struct_item ~ctx ~scopes fields rootpath item next)
  | None ->
  with_item_pending_chain ~ctx @@ fun ctx ->
  if in_compile_world ctx && not (item_in_compile_time_part item) then
    dummy_slots (item_bound_idents item) next fields
  else
  match item.str_desc with
  | Tstr_eval (expr, _) ->
      let body = next fields in
      Lsequence(transl_exp ~ctx ~scopes expr, body)
  | Tstr_value(rec_flag, Macro, pat_expr_list)
    when in_run_world ctx ->
      let ids = List.map macro_bound_id pat_expr_list in
      let body = next (List.rev_append ids fields) in
      macro_env_slots ~ctx ~scopes rec_flag pat_expr_list body
  | Tstr_value(rec_flag, Macro, pat_expr_list) ->
      let translated =
        transl_macro_group_functions ~ctx ~scopes rec_flag pat_expr_list
      in
      let body =
        next (List.rev_append (List.map fst translated) fields)
      in
      begin match rec_flag with
      | Nonrecursive ->
          List.fold_right
            (fun (id, fn) body -> Llet (Strict, Pgenval, id, fn, body))
            translated body
      | Recursive ->
          let rec_binding (id, fn) =
            match fn with
            | Lfunction def -> { id; def }
            | _ -> Misc.fatal_error "Translmod: a macro is not a function"
          in
          Lletrec (List.map rec_binding translated, body)
      end
  | Tstr_value(rec_flag, Static, pat_expr_list)
    when in_compile_world ctx ->
      List.iter
        (fun vb ->
           Translcore.check_no_objects vb.vb_expr;
           check_static_quotes ~ctx ~scopes vb)
        pat_expr_list;
      let mk_lam_let =
        transl_let ~ctx ~scopes ~in_structure:true rec_flag pat_expr_list in
      let ext_fields =
        List.rev_append (let_bound_idents pat_expr_list) fields in
      mk_lam_let (next ext_fields)
  | Tstr_value(_, Static, pat_expr_list) ->
      dummy_slots (let_bound_idents pat_expr_list) next fields
  | Tstr_value(rec_flag, Value, pat_expr_list) ->
      (* Translate bindings first *)
      let mk_lam_let =
        transl_let ~ctx ~scopes ~in_structure:true rec_flag pat_expr_list in
      let ext_fields =
        List.rev_append (let_bound_idents pat_expr_list) fields in
      (* Then, translate remainder of struct *)
      let body = next ext_fields in
      mk_lam_let body
  | Tstr_primitive descr ->
      record_primitive descr.prim_val;
      next fields
  | Tstr_type _ ->
      next fields
  | Tstr_typext(tyext) ->
      let ids = List.map (fun ext -> ext.ext_id) tyext.tyext_constructors in
      let body = next (List.rev_append ids fields) in
      transl_type_extension ~ctx ~scopes item.str_env rootpath tyext body
  | Tstr_exception ext ->
      let id = ext.tyexn_constructor.ext_id in
      let lam =
        transl_extension ~ctx ~scopes item.str_env rootpath
          ext.tyexn_constructor in
      let body = next (id::fields) in
      Llet(Strict, Pgenval, id, lam, body)
  | Tstr_module ({mb_presence=Mp_present} as mb)
    when template_definition mb.mb_expr <> None ->
      let id = mb.mb_id in
      let bound =
        transl_template_definition ~ctx ~scopes ~loc:mb.mb_loc id mb.mb_expr
      in
      let body = next (cons_opt id fields) in
      begin match id with
      | None ->
          Lsequence (Lprim (Pignore, [bound],
                            of_location ~scopes mb.mb_name.loc), body)
      | Some id -> Llet (Strict, Pgenval, id, bound, body)
      end
  | Tstr_module ({mb_presence=Mp_present} as mb)
    when template_application_parts mb.mb_expr <> None
         && Option.is_some ctx.template_body_apps ->
      transl_body_application ~ctx ~scopes (Option.get ctx.template_body_apps)
        mb fields next
  | Tstr_module ({mb_presence=Mp_present} as mb)
    when template_application_parts mb.mb_expr <> None ->
      let m_id, funct, argopt = template_application_checks ~ctx mb in
      let dummies, k =
        if mb.mb_id = None then [], (fun () -> next fields)
        else [m_id], (fun () -> next (m_id :: fields))
      in
      transl_application_binding ~ctx ~scopes ~loc:mb.mb_loc
        ~rescc:(template_application_rescc ~ctx mb.mb_expr)
        ~mixed_result:(Mtype.has_macro_components mb.mb_expr.mod_env
                         mb.mb_expr.mod_type)
        m_id funct argopt ~dummies fields next
        k
  | Tstr_include _ | Tstr_open _
    when Option.is_some ctx.template_body_apps
         && template_application_items item <> None ->
      let incl_loc, incl_mod, incl_type =
        Option.get (template_application_items item)
      in
      let acc = Option.get ctx.template_body_apps in
      let m_id = application_id incl_mod in
      let ids = bound_value_identifiers incl_type in
      let mb = application_binding ~loc:incl_loc incl_mod in
      transl_body_application ~ctx ~scopes acc mb fields
        (fun fields ->
           if in_compile_world ctx then
             rebind_compile_time_fields incl_mod.mod_env incl_type
               ~block:m_id ids fields next
           else
             let rec rebind pos fields = function
               | [] -> next fields
               | id :: rest ->
                   Llet (Alias, Pgenval, id,
                         Lprim (Pfield (pos, Pointer, Mutable),
                                [Lvar m_id], Loc_unknown),
                         rebind (pos + 1) (id :: fields) rest)
             in
             rebind 0 fields ids)
  | Tstr_include _ | Tstr_open _
    when template_application_items item <> None ->
      let loc, incl_mod, incl_type =
        Option.get (template_application_items item)
      in
      let funct, argopt = Option.get (template_application_parts incl_mod) in
      template_application_mode_check ~ctx ~loc;
      let m_id = application_id incl_mod in
      let ids = bound_value_identifiers incl_type in
      let rebind_idents fields ids =
        rebind_fields ~scopes ~loc ~block:m_id ids fields next
      in
      transl_application_binding ~ctx ~scopes ~loc
        ~rescc:(template_application_rescc ~ctx incl_mod)
        ~mixed_result:(Mtype.has_macro_components incl_mod.mod_env
                         incl_mod.mod_type)
        m_id funct argopt ~dummies:ids fields next
        (fun () ->
           if in_compile_world ctx then
             rebind_compile_time_fields incl_mod.mod_env incl_type
               ~block:m_id ids fields next
           else rebind_idents fields ids)
  | Tstr_module ({mb_presence=Mp_present} as mb)
    when in_compile_world ctx
         && (is_literal_structure mb.mb_expr
             || ((is_plain_functor mb.mb_expr
                  || is_plain_application mb.mb_expr)
                 && binds_at_compile_time mb.mb_expr)
             || ((template_body_item ctx || making_component_calls ctx)
                 && module_has_template_application mb.mb_expr)) ->
      let id = mb.mb_id in
      let subscopes = match id with
        | None -> scopes
        | Some id -> enter_module_definition ~scopes id in
      transl_module_hoisted ~ctx ~scopes:subscopes Tcoerce_none
        (Option.bind id (field_path rootpath)) mb.mb_expr
        (fun block ->
           let block =
             if Mtype.has_macro_components mb.mb_expr.mod_env
                  mb.mb_expr.mod_type
             then block
             else Lconst const_unit
           in
           let body = next (cons_opt id fields) in
           match id with
           | None ->
               Lsequence (Lprim (Pignore, [block],
                                 of_location ~scopes mb.mb_name.loc), body)
           | Some id -> Llet (Strict, Pgenval, id, block, body))
  | Tstr_module ({mb_presence=Mp_present} as mb) ->
      let id = mb.mb_id in
      (* Translate module first *)
      let subscopes = match id with
        | None -> scopes
        | Some id -> enter_module_definition ~scopes id in
      let module_body =
        transl_module ~ctx ~scopes:subscopes Tcoerce_none
          (Option.bind id (field_path rootpath)) mb.mb_expr
      in
      let module_body =
        Translattribute.add_inline_attribute module_body mb.mb_loc
          mb.mb_attributes
      in
      (* Translate remainder second *)
      let body = next (cons_opt id fields) in
      begin match id with
      | None ->
          Lsequence (Lprim(Pignore, [module_body],
                           of_location ~scopes mb.mb_name.loc), body)
      | Some id ->
          Llet(pure_module mb.mb_expr, Pgenval, id, module_body, body)
      end
  | Tstr_module ({mb_presence=Mp_absent}) ->
      next fields
  | Tstr_recmodule bindings ->
      let ext_fields =
        List.rev_append (List.filter_map (fun mb -> mb.mb_id) bindings)
          fields
      in
      let body = next ext_fields in
      let lam =
        compile_recmodule ~scopes (fun id modl ->
            match id with
            | None -> transl_module ~ctx ~scopes Tcoerce_none None modl
            | Some id ->
                transl_module ~ctx
                  ~scopes:(enter_module_definition ~scopes id)
                  Tcoerce_none (field_path rootpath id) modl
          ) bindings body
      in
      lam
  | Tstr_class cl_list ->
      let (ids, class_bindings) = transl_class_bindings ~ctx ~scopes cl_list in
      let body = next (List.rev_append ids fields) in
      Value_rec_compiler.compile_letrec class_bindings body
  | Tstr_include incl ->
      let ids = bound_value_identifiers incl.incl_type in
      let modl = incl.incl_mod in
      let mid = Ident.create_local "include" in
      let rebind_idents fields ids =
        rebind_fields ~scopes ~loc:incl.incl_loc ~block:mid ids fields next
      in
      if in_compile_world ctx then
        transl_module_hoisted ~ctx ~scopes Tcoerce_none None modl
          (fun block ->
             if Mtype.has_macro_components modl.mod_env
                  (Mty_signature incl.incl_type)
             then Llet (Strict, Pgenval, mid, block, rebind_idents fields ids)
             else
               Lsequence (Lprim (Pignore, [block], Loc_unknown),
                          dummy_slots ids next fields))
      else
        Llet(pure_module modl, Pgenval, mid,
             transl_module ~ctx ~scopes Tcoerce_none None modl,
             rebind_idents fields ids)
  | Tstr_open od ->
      let pure = pure_module od.open_expr in
      (* this optimization shouldn't be needed because Simplif would
         actually remove the [Llet] when it's not used.
         But since [scan_used_globals] runs before Simplif, we need to do
         it. *)
      begin match od.open_bound_items with
      | [] when pure = Alias ->
          next fields
      | _ ->
          let ids = bound_value_identifiers od.open_bound_items in
          let mid = Ident.create_local "open" in
          let rebind_idents fields ids =
            rebind_fields ~scopes ~loc:od.open_loc ~block:mid ids fields next
          in
          if in_compile_world ctx then
            transl_module_hoisted ~ctx ~scopes Tcoerce_none None od.open_expr
              (fun block ->
                 if Mtype.has_macro_components od.open_expr.mod_env
                      (Mty_signature od.open_bound_items)
                 then
                   Llet (Strict, Pgenval, mid, block,
                         rebind_idents fields ids)
                 else
                   Lsequence (Lprim (Pignore, [block], Loc_unknown),
                              dummy_slots ids next fields))
          else
            Llet(pure, Pgenval, mid,
                 transl_module ~ctx ~scopes Tcoerce_none None od.open_expr,
                 rebind_idents fields ids)
      end
  | Tstr_modtype _
  | Tstr_class_type _
  | Tstr_attribute _ ->
      next fields

let _ =
  Translcore.transl_module :=
    (fun ~ctx ~scopes cc rootpath mexp ->
       transl_module ~ctx:{ ctx with single_block = true } ~scopes cc
         rootpath mexp);
  Translcore.transl_struct_item :=
    (fun ~ctx ~scopes fields rootpath item next ->
       transl_struct_item ~ctx:{ ctx with single_block = true } ~scopes
         fields rootpath item next)

(* Introduce dependencies on modules referenced only by "external". *)

let scan_used_globals lam =
  let is_compunit id = not (Ident.is_predef id) in
  let globals = ref Ident.Set.empty in
  let rec scan lam =
    Lambda.iter_head_constructor scan lam;
    match lam with
      Lprim ((Pgetglobal id | Psetglobal id), _, _) when (is_compunit id) ->
        globals := Ident.Set.add id !globals
    | _ -> ()
  in
  scan lam; !globals

type linked_part =
  | Run_time_object
  | Compile_time_object
  | Static_program

let required_globals ~flambda part body =
  let compile_time =
    match part with
    | Run_time_object -> false
    | Compile_time_object | Static_program -> true
  in
  let globals = scan_used_globals body in
  let add_global id req =
    if not flambda && Ident.Set.mem id globals then
      req
    else
      Ident.Set.add id req
  in
  let required =
    List.fold_left
      (fun acc path -> add_global (Path.head path) acc)
      (if flambda then globals else Ident.Set.empty)
      (Translprim.get_used_primitives ~compile_time)
  in
  let units =
    match part with
    | Run_time_object -> Env.get_required_globals ~compile_time:false
    | Static_program ->
        List.filter (fun id -> Env.is_static_stage_unit (Ident.name id))
          (Env.get_required_globals ~compile_time:true)
    | Compile_time_object ->
        []
  in
  List.fold_right add_global units required

(* Compile an implementation *)

let module_block_size component_names coercion =
  match coercion with
  | Tcoerce_none -> List.length component_names
  | Tcoerce_structure (l, _) -> List.length l
  | Tcoerce_functor _
  | Tcoerce_primitive _
  | Tcoerce_alias _ -> assert false

let transl_implementation_flambda ~ctx module_name (str, cc) =
  reset_labels ();
  primitive_declarations := [];
  Translprim.clear_used_primitives ();
  let module_id = Ident.create_persistent module_name in
  let scopes = enter_module_definition ~scopes:empty_scopes module_id in
  let body =
    Translobj.transl_label_init
      (fun () -> transl_struct ~ctx ~scopes Loc_unknown [] cc
                   (global_path module_id) str)
  in
  let size =
    module_block_size (bound_value_identifiers str.str_type) cc in
  { module_ident = module_id;
    main_module_block_size = size;
    required_globals = required_globals ~flambda:true Run_time_object body;
    code = body }

let transl_implementation ~ctx module_name (str, cc) =
  let implementation =
    transl_implementation_flambda ~ctx module_name (str, cc)
  in
  let code =
    Lprim (Psetglobal implementation.module_ident, [implementation.code],
           Loc_unknown)
  in
  { implementation with code }

let macros_global module_name =
  Ident.create_persistent (Unit_info.macros_modname module_name)

let call_static_support m args =
  let unit = Lprim (Pgetglobal (Ident.create_persistent m), [], Loc_unknown) in
  Lapply { ap_func = Lprim (Pfield (0, Pointer, Immutable), [unit],
                            Loc_unknown);
           ap_args = args;
           ap_loc = Loc_unknown;
           ap_tailcall = Default_tailcall;
           ap_inlined = Default_inline;
           ap_specialised = Default_specialise }

(* Build the list of value identifiers defined by a toplevel structure
   (excluding primitive declarations). *)

let rec defined_idents = function
    [] -> []
  | item :: rem ->
    match item.str_desc with
    | Tstr_eval _ -> defined_idents rem
    | Tstr_value(_rec_flag, _, pat_expr_list) ->
      let_bound_idents pat_expr_list @ defined_idents rem
    | Tstr_primitive _ -> defined_idents rem
    | Tstr_type _ -> defined_idents rem
    | Tstr_typext tyext ->
      List.map (fun ext -> ext.ext_id) tyext.tyext_constructors
      @ defined_idents rem
    | Tstr_exception ext -> ext.tyexn_constructor.ext_id :: defined_idents rem
    | Tstr_module {mb_id = Some id; mb_presence=Mp_present} ->
      id :: defined_idents rem
    | Tstr_module ({mb_id = None}
                  |{mb_presence=Mp_absent}) -> defined_idents rem
    | Tstr_recmodule decls ->
      List.filter_map (fun mb -> mb.mb_id) decls @ defined_idents rem
    | Tstr_modtype _ -> defined_idents rem
    | Tstr_open od ->
      bound_value_identifiers od.open_bound_items @ defined_idents rem
    | Tstr_class cl_list ->
      List.map (fun (ci, _) -> ci.ci_id_class) cl_list @ defined_idents rem
    | Tstr_class_type _ -> defined_idents rem
    | Tstr_include incl ->
      bound_value_identifiers incl.incl_type @ defined_idents rem
    | Tstr_attribute _ -> defined_idents rem

(* second level idents (module M = struct ... let id = ... end),
   and all sub-levels idents *)
let rec more_idents = function
    [] -> []
  | item :: rem ->
    match item.str_desc with
    | Tstr_eval _ -> more_idents rem
    | Tstr_value _ -> more_idents rem
    | Tstr_primitive _ -> more_idents rem
    | Tstr_type _ -> more_idents rem
    | Tstr_typext _ -> more_idents rem
    | Tstr_exception _ -> more_idents rem
    | Tstr_recmodule _ -> more_idents rem
    | Tstr_modtype _ -> more_idents rem
    | Tstr_open od ->
        let rest = more_idents rem in
        begin match od.open_expr.mod_desc with
        | Tmod_structure str -> all_idents str.str_items @ rest
        | _ -> rest
        end
    | Tstr_class _ -> more_idents rem
    | Tstr_class_type _ -> more_idents rem
    | Tstr_include{incl_mod={mod_desc =
                             Tmod_constraint ({mod_desc = Tmod_structure str},
                                              _, _, _)
                            | Tmod_structure str }} ->
        all_idents str.str_items @ more_idents rem
    | Tstr_include _ -> more_idents rem
    | Tstr_module
        {mb_presence=Mp_present; mb_expr={mod_desc = Tmod_structure str}}
    | Tstr_module
        {mb_presence=Mp_present;
         mb_expr={mod_desc=
           Tmod_constraint ({mod_desc = Tmod_structure str}, _, _, _)}} ->
        all_idents str.str_items @ more_idents rem
    | Tstr_module _ -> more_idents rem
    | Tstr_attribute _ -> more_idents rem

and all_idents = function
    [] -> []
  | item :: rem ->
    match item.str_desc with
    | Tstr_eval _ -> all_idents rem
    | Tstr_value(_rec_flag, _, pat_expr_list) ->
      let_bound_idents pat_expr_list @ all_idents rem
    | Tstr_primitive _ -> all_idents rem
    | Tstr_type _ -> all_idents rem
    | Tstr_typext tyext ->
      List.map (fun ext -> ext.ext_id) tyext.tyext_constructors
      @ all_idents rem
    | Tstr_exception ext -> ext.tyexn_constructor.ext_id :: all_idents rem
    | Tstr_recmodule decls ->
      List.filter_map (fun mb -> mb.mb_id) decls @ all_idents rem
    | Tstr_modtype _ -> all_idents rem
    | Tstr_open od ->
        let rest = all_idents rem in
        begin match od.open_expr.mod_desc with
        | Tmod_structure str ->
          bound_value_identifiers od.open_bound_items
          @ all_idents str.str_items
          @ rest
        | _ -> bound_value_identifiers od.open_bound_items @ rest
        end
    | Tstr_class cl_list ->
      List.map (fun (ci, _) -> ci.ci_id_class) cl_list @ all_idents rem
    | Tstr_class_type _ -> all_idents rem

    | Tstr_include{incl_type;
                   incl_mod={mod_desc =
                     ( Tmod_constraint({mod_desc=Tmod_structure str}, _, _, _)
                     | Tmod_structure str )}} ->
        bound_value_identifiers incl_type
        @ all_idents str.str_items
        @ all_idents rem
    | Tstr_include incl ->
      bound_value_identifiers incl.incl_type @ all_idents rem

    | Tstr_module
        { mb_id = Some id;
          mb_presence=Mp_present;
          mb_expr={mod_desc = Tmod_structure str} }
    | Tstr_module
        { mb_id = Some id;
          mb_presence = Mp_present;
          mb_expr =
            {mod_desc =
               Tmod_constraint ({mod_desc = Tmod_structure str}, _, _, _)}} ->
        id :: all_idents str.str_items @ all_idents rem
    | Tstr_module {mb_id = Some id;mb_presence=Mp_present} ->
        id :: all_idents rem
    | Tstr_module ({mb_id = None} | {mb_presence=Mp_absent}) -> all_idents rem
    | Tstr_attribute _ -> all_idents rem


(* A variant of transl_structure used to compile toplevel structure definitions
   for the native-code compiler. Store the defined values in the fields
   of the global as soon as they are defined, in order to reduce register
   pressure.  Also rewrites the defining expressions so that they
   refer to earlier fields of the structure through the fields of
   the global, not by their names.
   "map" is a table from defined idents to (pos in global block, coercion).
   "prim" is a list of (pos in global block, primitive declaration). *)

let transl_store_subst = ref Ident.Map.empty
  (** In the native toplevel, this reference is threaded through successive
      calls of transl_store_structure *)

let nat_toplevel_name id =
  try match Ident.Map.find id !transl_store_subst with
    | Lprim(Pfield (pos, _, _),
            [Lprim(Pgetglobal glob, [], _)], _) -> (glob,pos)
    | _ -> raise Not_found
  with Not_found ->
    fatal_error("Translmod.nat_toplevel_name: " ^ Ident.unique_name id)

let field_of_str ~ctx loc str =
  let ids = Array.of_list (defined_idents str.str_items) in
  fun (pos, cc) ->
    match cc with
    | Tcoerce_primitive { pc_loc = _; pc_desc; pc_env; pc_type; } ->
        Translprim.transl_primitive loc pc_desc pc_env pc_type None
    | Tcoerce_alias (env, path, cc) ->
        let lam = transl_module_path ~ctx loc env path in
        apply_coercion ~ctx loc Alias cc lam
    | _ -> apply_coercion ~ctx loc Strict cc (Lvar ids.(pos))

let hole_variables = ref Ident.Map.empty

let lambda_subst subst lam =
  let hole_variable id =
    match Ident.Map.find_opt id !hole_variables with
    | Some v -> v
    | None ->
        let v = Ident.rename id in
        hole_variables := Ident.Map.add id v !hole_variables;
        v
  in
  let rec bind_at_holes lam =
    match lam with
    | Lsplice sp ->
        let fields = ref [] in
        let arg id =
          match Ident.Map.find_opt id subst with
          | None -> id
          | Some field ->
              let v = hole_variable id in
              fields := (v, field) :: !fields;
              v
        in
        let hole = Lsplice { sp with sp_args = List.map arg sp.sp_args } in
        List.fold_left
          (fun body (v, field) -> Llet (Strict, Pgenval, v, field, body))
          hole !fields
    | _ -> Lambda.shallow_map bind_at_holes lam
  in
  Lambda.subst (fun _ _ env -> env) subst (bind_at_holes lam)

let transl_store_structure ~ctx ~scopes glob map prims aliases str =
  let rec transl_store ~scopes rootpath subst cont = function
    [] ->
      transl_store_subst := subst;
      lambda_subst subst cont
    | item :: rem when hoistable_item ~ctx item <> None ->
        let apps, item = Option.get (hoistable_item ~ctx item) in
        bind_hidden_applications ~ctx ~scopes
          ~transform:(lambda_subst subst) apps
          (fun () -> transl_store ~scopes rootpath subst cont (item :: rem))
    | item :: rem ->
        match item.str_desc with
        | Tstr_eval (expr, _attrs) ->
            Lsequence(lambda_subst subst (transl_exp ~ctx ~scopes expr),
                      transl_store ~scopes rootpath subst cont rem)
        | Tstr_value(_, Static, pat_expr_list) ->
            let ids = let_bound_idents pat_expr_list in
            let lam =
              List.fold_right
                (fun id body ->
                   Llet (Alias, Pgenval, id, Lconst const_unit, body))
                ids
                (store_idents Loc_unknown ids)
            in
            Lsequence(lambda_subst subst lam,
                      transl_store ~scopes rootpath
                        (add_idents false ids subst) cont rem)
        | Tstr_value(rec_flag, Macro, pat_expr_list) ->
            let ids = List.map macro_bound_id pat_expr_list in
            let lam =
              macro_env_slots ~ctx ~scopes rec_flag pat_expr_list
                (store_idents Loc_unknown ids)
            in
            Lsequence(lambda_subst subst lam,
                      transl_store ~scopes rootpath
                        (add_idents false ids subst) cont rem)
        | Tstr_value(rec_flag, _, pat_expr_list) ->
            let ids = let_bound_idents pat_expr_list in
            let lam =
              transl_let ~ctx ~scopes ~in_structure:true rec_flag pat_expr_list
                (store_idents Loc_unknown ids)
            in
            Lsequence(lambda_subst subst lam,
                      transl_store ~scopes rootpath
                        (add_idents false ids subst) cont rem)
        | Tstr_primitive descr ->
            record_primitive descr.prim_val;
            transl_store ~scopes rootpath subst cont rem
        | Tstr_type _ ->
            transl_store ~scopes rootpath subst cont rem
        | Tstr_typext(tyext) ->
            let ids =
              List.map (fun ext -> ext.ext_id) tyext.tyext_constructors
            in
            let lam =
              transl_type_extension ~ctx ~scopes item.str_env rootpath tyext
                                    (store_idents Loc_unknown ids)
            in
            Lsequence(lambda_subst subst lam,
                      transl_store ~scopes rootpath
                        (add_idents false ids subst) cont rem)
        | Tstr_exception ext ->
            let id = ext.tyexn_constructor.ext_id in
            let loc = of_location ~scopes ext.tyexn_constructor.ext_loc in
            let lam =
              transl_extension ~ctx ~scopes item.str_env rootpath
                ext.tyexn_constructor
            in
            Lsequence(Llet(Strict, Pgenval, id,
                           lambda_subst subst lam,
                           store_ident loc id),
                      transl_store ~scopes rootpath
                        (add_ident false id subst) cont rem)
        | Tstr_module ({mb_presence=Mp_present} as mb)
          when template_definition mb.mb_expr <> None ->
            let value =
              transl_template_definition ~ctx ~scopes ~loc:mb.mb_loc mb.mb_id
                mb.mb_expr
            in
            begin match mb.mb_id with
            | None ->
                Lsequence
                  (Lprim (Pignore,
                          [lambda_subst subst value],
                          of_location ~scopes mb.mb_name.loc),
                   transl_store ~scopes rootpath subst cont rem)
            | Some id ->
                Llet (Strict, Pgenval, id,
                      lambda_subst subst value,
                      Lsequence
                        (store_ident (of_location ~scopes mb.mb_loc) id,
                         transl_store ~scopes rootpath
                           (add_ident true id subst) cont rem))
            end
        | Tstr_module ({mb_presence=Mp_present} as mb)
          when template_application_parts mb.mb_expr <> None ->
            let m_id, funct, argopt = template_application_checks ~ctx mb in
            let loc = of_location ~scopes mb.mb_loc in
            let value =
              apply_coercion ~ctx loc Strict
                (template_application_rescc ~ctx mb.mb_expr)
                (template_application_hole ctx m_id loc)
            in
            bind_literal_template_functor ~ctx ~scopes
              ~transform:(lambda_subst subst) m_id funct
              (bind_literal_template_argument ~ctx ~scopes
                 ~transform:(lambda_subst subst) m_id argopt
                 (match mb.mb_id with
                  | None ->
                      Lsequence
                        (Lprim (Pignore, [value], loc),
                         transl_store ~scopes rootpath subst cont rem)
                  | Some _ ->
                      Llet (Strict, Pgenval, m_id, value,
                            Lsequence
                              (store_ident loc m_id,
                               transl_store ~scopes rootpath
                                 (add_ident true m_id subst) cont rem))))
        | Tstr_include _ | Tstr_open _
          when template_application_items item <> None ->
            let loc, incl_mod, incl_type =
              Option.get (template_application_items item)
            in
            let funct, argopt =
              Option.get (template_application_parts incl_mod)
            in
            template_application_mode_check ~ctx ~loc;
            let m_id = application_id incl_mod in
            let ids = bound_value_identifiers incl_type in
            let sloc = of_location ~scopes loc in
            let rec store_incl_idents pos = function
              | [] -> transl_store ~scopes rootpath
                        (add_idents true ids subst) cont rem
              | id :: idl ->
                  Llet (Alias, Pgenval, id,
                        Lprim (Pfield (pos, Pointer, Mutable), [Lvar m_id],
                               sloc),
                        Lsequence (store_ident sloc id,
                                   store_incl_idents (pos + 1) idl))
            in
            bind_literal_template_functor ~ctx ~scopes
              ~transform:(lambda_subst subst) m_id funct
              (bind_literal_template_argument ~ctx ~scopes
                 ~transform:(lambda_subst subst) m_id argopt
                 (Llet (Strict, Pgenval, m_id,
                        apply_coercion ~ctx sloc Strict
                          (template_application_rescc ~ctx incl_mod)
                          (template_application_hole ctx m_id sloc),
                        store_incl_idents 0 ids)))
        | Tstr_module
            {mb_id=None; mb_name; mb_presence=Mp_present; mb_expr=modl;
             mb_loc=loc; mb_attributes} ->
            let lam =
              Translattribute.add_inline_attribute
                (transl_module ~ctx ~scopes Tcoerce_none None modl)
                loc mb_attributes
            in
            Lsequence(
              Lprim(Pignore,[lambda_subst subst lam],
                    of_location ~scopes mb_name.loc),
              transl_store ~scopes rootpath subst cont rem
            )
        | Tstr_module{mb_id=Some id;mb_loc=loc;mb_presence=Mp_present;
                      mb_expr={mod_desc = Tmod_structure str}}
        | Tstr_module{mb_id=Some id;mb_loc=loc;mb_presence=Mp_present;
                      mb_expr={mod_desc = Tmod_constraint (
                          {mod_desc = Tmod_structure str}, _, _,
                          Tcoerce_none)}} ->
            let loc = of_location ~scopes loc in
            let lam =
              transl_store
                ~scopes:(enter_module_definition ~scopes id)
                (field_path rootpath id) subst
                lambda_unit str.str_items
            in
            (* Careful: see next case *)
            let subst = !transl_store_subst in
            Lsequence(lam,
                      Llet(Strict, Pgenval, id,
                           lambda_subst subst
                             (Lprim(Pmakeblock(0, Immutable, None),
                                    List.map (fun id -> Lvar id)
                                      (defined_idents str.str_items), loc)),
                           Lsequence(store_ident loc id,
                                     transl_store ~scopes rootpath
                                                  (add_ident true id subst)
                                                  cont rem)))
        | Tstr_module{
            mb_id=Some id;mb_loc=loc;mb_presence=Mp_present;
            mb_expr= {
              mod_desc = Tmod_constraint (
                  {mod_desc = Tmod_structure str}, _, _,
                  (Tcoerce_structure (map, _) as _cc))}
          } ->
            (*    Format.printf "coerc id %s: %a@." (Ident.unique_name id)
                                Includemod.print_coercion cc; *)
            let loc = of_location ~scopes loc in
            let lam =
              transl_store
                ~scopes:(enter_module_definition ~scopes id)
                (field_path rootpath id) subst
                lambda_unit str.str_items
            in
            (* Careful: see next case *)
            let subst = !transl_store_subst in
            let field = field_of_str ~ctx loc str in
            Lsequence(lam,
                      Llet(Strict, Pgenval, id,
                           lambda_subst subst
                             (Lprim(Pmakeblock(0, Immutable, None),
                                    List.map field map, loc)),
                           Lsequence(store_ident loc id,
                                     transl_store ~scopes rootpath
                                                  (add_ident true id subst)
                                                  cont rem)))
        | Tstr_module
            {mb_id=Some id; mb_presence=Mp_present; mb_expr=modl;
             mb_loc=loc; mb_attributes} ->
            let lam =
              Translattribute.add_inline_attribute
                (transl_module
                   ~ctx ~scopes:(enter_module_definition ~scopes id)
                   Tcoerce_none (field_path rootpath id) modl)
                loc mb_attributes
            in
            (* Careful: the module value stored in the global may be different
               from the local module value, in case a coercion is applied.
               If so, keep using the local module value (id) in the remainder of
               the compilation unit (add_ident true returns subst unchanged).
               If not, we can use the value from the global
               (add_ident true adds id -> Pgetglobal... to subst). *)
            Llet(Strict, Pgenval, id, lambda_subst subst lam,
                 Lsequence(store_ident (of_location ~scopes loc) id,
                           transl_store ~scopes rootpath
                             (add_ident true id subst)
                             cont rem))
        | Tstr_module ({mb_presence=Mp_absent}) ->
            transl_store ~scopes rootpath subst cont rem
        | Tstr_recmodule bindings ->
            let ids = List.filter_map (fun mb -> mb.mb_id) bindings in
            compile_recmodule ~scopes
              (fun id modl ->
                 lambda_subst subst
                   (match id with
                    | None ->
                      transl_module ~ctx ~scopes Tcoerce_none None modl
                    | Some id ->
                      transl_module
                        ~ctx ~scopes:(enter_module_definition ~scopes id)
                        Tcoerce_none (field_path rootpath id) modl))
              bindings
              (Lsequence(store_idents Loc_unknown ids,
                         transl_store ~scopes rootpath
                           (add_idents true ids subst) cont rem))
        | Tstr_class cl_list ->
            let (ids, class_bindings) =
              transl_class_bindings ~ctx ~scopes cl_list
            in
            let lam =
              Value_rec_compiler.compile_letrec class_bindings
                (store_idents Loc_unknown ids)
            in
            Lsequence(lambda_subst subst lam,
                      transl_store ~scopes rootpath (add_idents false ids subst)
                        cont rem)

        | Tstr_include({
            incl_loc=loc;
            incl_mod= {
              mod_desc = Tmod_constraint (
                  ({mod_desc = Tmod_structure str}), _, _,
                  (Tcoerce_structure _ | Tcoerce_none))}
            | ({ mod_desc = Tmod_structure str});
            incl_type;
          } as incl) ->
            let lam =
              transl_store ~scopes None subst lambda_unit str.str_items
                (* It is tempting to pass rootpath instead of None
                   in order to give a more precise name to exceptions
                   in the included structured, but this would introduce
                   a difference of behavior compared to bytecode. *)
            in
            let subst = !transl_store_subst in
            let field = field_of_str ~ctx (of_location ~scopes loc) str in
            let ids0 = bound_value_identifiers incl_type in
            let rec loop ids args =
              match ids, args with
              | [], [] ->
                  transl_store ~scopes rootpath (add_idents true ids0 subst)
                    cont rem
              | id :: ids, arg :: args ->
                  Llet(Alias, Pgenval, id,
                       lambda_subst subst (field arg),
                       Lsequence(store_ident (of_location ~scopes loc) id,
                                 loop ids args))
              | _ -> assert false
            in
            let map =
              match incl.incl_mod.mod_desc with
              | Tmod_constraint (_, _, _, Tcoerce_structure (map, _)) ->
                 map
              | Tmod_structure _
              | Tmod_constraint (_, _, _, Tcoerce_none) ->
                 List.init (List.length ids0) (fun i -> i, Tcoerce_none)
              | _ -> assert false
            in
            Lsequence(lam, loop ids0 map)

        | Tstr_include incl ->
            let ids = bound_value_identifiers incl.incl_type in
            let modl = incl.incl_mod in
            let mid = Ident.create_local "include" in
            let loc = incl.incl_loc in
            let rec store_idents pos = function
              | [] -> transl_store
                        ~scopes rootpath (add_idents true ids subst) cont rem
              | id :: idl ->
                  Llet(Alias, Pgenval, id,
                       Lprim(Pfield (pos, Pointer, Mutable), [Lvar mid],
                                                 of_location ~scopes loc),
                       Lsequence(store_ident (of_location ~scopes loc) id,
                                 store_idents (pos + 1) idl))
            in
            Llet(Strict, Pgenval, mid,
                 lambda_subst subst
                   (transl_module ~ctx ~scopes Tcoerce_none None modl),
                 store_idents 0 ids)
        | Tstr_open od ->
            begin match od.open_expr.mod_desc with
            | Tmod_structure str ->
                let lam =
                  transl_store ~scopes rootpath subst lambda_unit str.str_items
                in
                let loc = of_location ~scopes od.open_loc in
                let ids = Array.of_list (defined_idents str.str_items) in
                let ids0 = bound_value_identifiers od.open_bound_items in
                let subst = !transl_store_subst in
                let rec store_idents pos = function
                  | [] -> transl_store ~scopes rootpath
                            (add_idents true ids0 subst) cont rem
                  | id :: idl ->
                      Llet(Alias, Pgenval, id, Lvar ids.(pos),
                           Lsequence(store_ident loc id,
                                     store_idents (pos + 1) idl))
                in
                Lsequence(lam, lambda_subst subst (store_idents 0 ids0))
            | _ ->
                let pure = pure_module od.open_expr in
                (* this optimization shouldn't be needed because Simplif would
                   actually remove the [Llet] when it's not used.
                   But since [scan_used_globals] runs before Simplif, we need to
                   do it. *)
                match od.open_bound_items with
                | [] when pure = Alias ->
                  transl_store ~scopes rootpath subst cont rem
                | _ ->
                    let ids = bound_value_identifiers od.open_bound_items in
                    let mid = Ident.create_local "open" in
                    let loc = of_location ~scopes od.open_loc in
                    let rec store_idents pos = function
                        [] -> transl_store ~scopes rootpath
                                (add_idents true ids subst) cont rem
                      | id :: idl ->
                          Llet(Alias, Pgenval, id,
                               Lprim(Pfield (pos, Pointer, Mutable),
                                     [Lvar mid], loc),
                               Lsequence(store_ident loc id,
                                         store_idents (pos + 1) idl))
                    in
                    Llet(
                      pure, Pgenval, mid,
                      lambda_subst subst
                        (transl_module ~ctx ~scopes Tcoerce_none None
                           od.open_expr),
                      store_idents 0 ids)
          end
        | Tstr_modtype _
        | Tstr_class_type _
        | Tstr_attribute _ ->
            transl_store ~scopes rootpath subst cont rem

  and store_ident loc id =
    try
      let (pos, cc) = Ident.find_same id map in
      let init_val = apply_coercion ~ctx loc Alias cc (Lvar id) in
      Lprim(Psetfield(pos, Pointer, Root_initialization),
            [Lprim(Pgetglobal glob, [], loc); init_val],
            loc)
    with Not_found ->
      fatal_error("Translmod.store_ident: " ^ Ident.unique_name id)

  and store_idents loc idlist =
    make_sequence (store_ident loc) idlist

  and add_ident may_coerce id subst =
    try
      let (pos, cc) = Ident.find_same id map in
      match cc with
        Tcoerce_none ->
          Ident.Map.add id
            (Lprim(Pfield (pos, Pointer, Immutable),
                   [Lprim(Pgetglobal glob, [], Loc_unknown)],
                   Loc_unknown))
            subst
      | _ ->
          if may_coerce then subst else assert false
    with Not_found ->
      assert false

  and add_idents may_coerce idlist subst =
    List.fold_right (add_ident may_coerce) idlist subst

  and store_primitive (pos, prim) cont =
    Lsequence(Lprim(Psetfield(pos, Pointer, Root_initialization),
                    [Lprim(Pgetglobal glob, [], Loc_unknown);
                     Translprim.transl_primitive Loc_unknown
                       prim.pc_desc prim.pc_env prim.pc_type None],
                    Loc_unknown),
              cont)

  and store_alias (pos, env, path, cc) =
    let path_lam = transl_module_path ~ctx Loc_unknown env path in
    let init_val = apply_coercion ~ctx Loc_unknown Strict cc path_lam in
    Lprim(Psetfield(pos, Pointer, Root_initialization),
          [Lprim(Pgetglobal glob, [], Loc_unknown);
           init_val],
          Loc_unknown)
  in
  let aliases = make_sequence store_alias aliases in
  List.fold_right store_primitive prims
    (transl_store ~scopes (global_path glob) !transl_store_subst aliases str)

(* Transform a coercion and the list of value identifiers defined by
   a toplevel structure into a table [id -> (pos, coercion)],
   with [pos] being the position in the global block where the value of
   [id] must be stored, and [coercion] the coercion to be applied to it.
   A given identifier may appear several times
   in the coercion (if it occurs several times in the signature); remember
   to assign it the position of its last occurrence.
   Identifiers that are not exported are assigned positions at the
   end of the block (beyond the positions of all exported idents).
   Also compute the total size of the global block,
   and the list of all primitives exported as values. *)

let build_ident_map restr idlist more_ids =
  let rec natural_map pos map prims aliases = function
    | [] ->
        (map, prims, aliases, pos)
    | id :: rem ->
        natural_map (pos+1)
          (Ident.add id (pos, Tcoerce_none) map) prims aliases rem
  in
  let (map, prims, aliases, pos) =
    match restr with
    | Tcoerce_none ->
        natural_map 0 Ident.empty [] [] idlist
    | Tcoerce_structure (pos_cc_list, _id_pos_list) ->
        (* ignore _id_pos_list as the ids are already bound *)
        let idarray = Array.of_list idlist in
        let rec export_map pos map prims aliases undef = function
          | [] ->
              natural_map pos map prims aliases undef
          | (_source_pos, Tcoerce_primitive p) :: rem ->
              export_map (pos + 1) map
                ((pos, p) :: prims) aliases undef rem
          | (_source_pos, Tcoerce_alias(env, path, cc)) :: rem ->
              export_map (pos + 1) map prims
                ((pos, env, path, cc) :: aliases) undef rem
          | (source_pos, cc) :: rem ->
              let id = idarray.(source_pos) in
              export_map (pos + 1) (Ident.add id (pos, cc) map)
                prims aliases (list_remove id undef) rem
        in
        export_map 0 Ident.empty [] [] idlist pos_cc_list
    | _ ->
        fatal_error "Translmod.build_ident_map"
  in
  natural_map pos map prims aliases more_ids

(* Compile an implementation using transl_store_structure
   (for the native-code compiler). *)

let transl_store_gen ~ctx ~scopes module_name ({ str_items = str }, restr)
    topl =
  reset_labels ();
  primitive_declarations := [];
  Translprim.clear_used_primitives ();
  let module_id = Ident.create_persistent module_name in
  let (map, prims, aliases, size) =
    build_ident_map restr (defined_idents str) (more_idents str) in
  let f = function
    | [ { str_desc = Tstr_eval (expr, _attrs) } ] when topl ->
        assert (size = 0);
        lambda_subst !transl_store_subst (transl_exp ~ctx ~scopes expr)
    | str -> transl_store_structure ~ctx ~scopes module_id map prims aliases str
  in
  transl_store_label_init module_id size f str
  (*size, transl_label_init (transl_store_structure module_id map prims str)*)

let transl_store_phrases ~ctx module_name str =
  let scopes =
    enter_module_definition ~scopes:empty_scopes
      (Ident.create_persistent module_name)
  in
  transl_store_gen ~ctx ~scopes module_name (str,Tcoerce_none) true

let transl_store_implementation ~ctx module_name (str, restr) =
  let s = !transl_store_subst in
  transl_store_subst := Ident.Map.empty;
  hole_variables := Ident.Map.empty;
  let module_ident = Ident.create_persistent module_name in
  let scopes = enter_module_definition ~scopes:empty_scopes module_ident in
  let (i, code) =
    transl_store_gen ~ctx ~scopes module_name (str, restr) false
  in
  transl_store_subst := s;
  { Lambda.main_module_block_size = i;
    code;
    (* module_ident is not used by closure, but this allow to share
       the type with the flambda version *)
    module_ident;
    required_globals = required_globals ~flambda:true Run_time_object code }

let template_splice_report_of report application =
  let loc = Ident.create_local "loc" in
  let splice = Ident.create_local "splice" in
  lfunction ~kind:Curried ~params:[ (loc, Pgenval); (splice, Pgenval) ]
    ~return:Pgenval ~attr:default_function_attribute ~loc:Loc_unknown
    ~body:
      (report (Some application) (Lvar loc)
         (Lapply { ap_func = Lvar splice; ap_args = [ lambda_unit ];
                   ap_loc = Loc_unknown; ap_tailcall = Default_tailcall;
                   ap_inlined = Default_inline;
                   ap_specialised = Default_specialise }))

let enclosing_bindings marker lam =
  let rec find lam =
    match lam with
    | Lvar id when Ident.same id marker -> Some []
    | Llet (_, _, id, def, body) ->
        begin match find body with
        | Some ids -> Some (id :: ids)
        | None -> find def
        end
    | Lletrec (bindings, body) ->
        Option.map (fun ids -> List.map (fun b -> b.id) bindings @ ids)
          (find body)
    | Lstaticcatch (body, (_, params), handler) ->
        begin match find handler with
        | Some ids -> Some (List.map fst params @ ids)
        | None -> find body
        end
    | Lfunction _ -> None
    | _ ->
        let found = ref None in
        let visit lam = if Option.is_none !found then found := find lam in
        shallow_iter ~tail:visit ~non_tail:visit lam;
        !found
  in
  Option.value (find lam) ~default:[]

let transl_compile_time_code ?(native = false) ?(run_time = true)
    module_name (str, cc) ~source_file =
  Translprim.clear_used_primitives ();
  let module_id = Ident.create_persistent module_name in
  let scopes = enter_module_definition ~scopes:empty_scopes module_id in

  let static_report application loc what body =
    call_static_support "Static_report"
      [loc;
       Translquote.const what;
       Translquote.const (application : Location.t option);
       Lambda.thunk (Ident.create_local "*report*") body]
  in
  let splice_report application loc code =
    static_report application loc "this splice" code
  in

  let ctx =
    { (initial_context ()) with
      template_apps_mode = Tapps_items;
      template_splice_report = Some (template_splice_report_of splice_report) }
  in

  let scope = Ident.create_local "*scope*" in
  let size = module_block_size (bound_value_identifiers str.str_type) cc in
  let object_code =
    protect_refs [R (Clflags.native_code, false)] @@ fun () ->
    in_world ctx Compile_world @@ fun ctx ->
      let compile_time_cc = unit_compile_time_coercion ~ctx str cc in
      let uncoerced =
        match cc, compile_time_cc with
        | Tcoerce_none, _ -> false
        | _, Tcoerce_none -> true
        | _, _ -> false
      in
      transl_struct ~ctx ~scopes Loc_unknown [] compile_time_cc
        (Some (Path.Pident module_id)) str
        ~cont:(fun macros_block ->
          let set fields =
            Lprim (Psetglobal (macros_global module_name),
                   [Lprim (Pmakeblock (0, Immutable, None),
                           fields @ [ Lvar scope ], Loc_unknown)],
                   Loc_unknown)
          in
          if uncoerced then set (List.init size (fun _ -> lambda_unit))
          else
            match macros_block with
            | Lprim (Pmakeblock (0, Immutable, _), fields, _)
              when List.compare_length_with fields size = 0 ->
                set fields
            | _ ->
                let block = Ident.create_local "*macros*" in
                Llet (Strict, Pgenval, block, macros_block,
                      set (List.init size (fun i ->
                             Lprim (Pfield (i, Pointer, Immutable),
                                    [Lvar block], Loc_unknown)))))
  in
  let object_required_globals =
    required_globals ~flambda:false Compile_time_object object_code in
  let exported = enclosing_bindings scope object_code in
  let compile_time_object =
    { module_ident = macros_global module_name;
      main_module_block_size = size + 1;
      required_globals = object_required_globals;
      code =
        Lambda.subst (fun _ _ env -> env)
          (Ident.Map.singleton scope
             (Lprim (Pmakeblock (0, Immutable, None),
                     List.map (fun id -> Lvar id) exported, Loc_unknown)))
          object_code }
  in
  if not run_time then compile_time_object, None
  else begin
    let run_time, bind_splice_thunks =
      with_splice_thunks ~ctx ~scopes
        ~report:(fun loc code ->
          splice_report None (Translquote.const (loc : Location.t)) code)
        (fun ctx ->
           if not native then transl_implementation ~ctx module_name (str, cc)
           else if Config.flambda then
             transl_implementation_flambda ~ctx module_name (str, cc)
           else transl_store_implementation ~ctx module_name (str, cc))
    in
    let static_id = Ident.create_persistent (module_name ^ "$static") in
    let code =
      bind_splice_thunks ~others:!(ctx.application_fragments)
        (Lsequence
           (call_static_support "Static_holes"
              [Translquote.quote_module_holes run_time.code],
            Lprim (Psetglobal static_id,
                   [Lprim (Pmakeblock (0, Immutable, None),
                           [Lconst const_unit], Loc_unknown)],
                   Loc_unknown)))
    in
    let code =
      let block = Ident.create_local "*scope*" in
      Llet (Strict, Pgenval, block,
            Lprim (Pfield (size, Pointer, Immutable),
                   [Lprim (Pgetglobal (macros_global module_name), [],
                           Loc_unknown)],
                   Loc_unknown),
            List.fold_right
              (fun (i, id) body ->
                 Llet (Alias, Pgenval, id,
                       Lprim (Pfield (i, Pointer, Immutable),
                              [Lvar block], Loc_unknown),
                       body))
              (List.mapi (fun i id -> (i, id)) exported) code)
    in
    let code =
      static_report None (Translquote.const (Location.in_file source_file))
        "the compile-time part of this unit" code
    in
    compile_time_object,
    Some ({ module_ident = static_id;
            main_module_block_size = 1;
            required_globals =
              required_globals ~flambda:false Static_program code;
            code },
          run_time)
  end

(* Compile a toplevel phrase *)

let toploop_ident = Ident.create_persistent "Toploop"
let toploop_getvalue_pos = 0 (* position of getvalue in module Toploop *)
let toploop_setvalue_pos = 1 (* position of setvalue in module Toploop *)

let aliased_idents = ref Ident.empty

let set_toplevel_unique_name id =
  aliased_idents :=
    Ident.add id (Ident.unique_toplevel_name id) !aliased_idents

let toplevel_name id =
  try Ident.find_same id !aliased_idents
  with Not_found -> Ident.name id

let toploop_getvalue_key key =
  Lapply{
    ap_loc=Loc_unknown;
    ap_func=Lprim(Pfield (toploop_getvalue_pos, Pointer, Mutable),
                  [Lprim(Pgetglobal toploop_ident, [], Loc_unknown)],
                  Loc_unknown);
    ap_args=[Lconst(Const_immstring key)];
    ap_tailcall=Default_tailcall;
    ap_inlined=Default_inline;
    ap_specialised=Default_specialise;
  }

let toploop_getvalue id = toploop_getvalue_key (toplevel_name id)

let toploop_setvalue_key key lam =
  Lapply{
    ap_loc=Loc_unknown;
    ap_func=Lprim(Pfield (toploop_setvalue_pos, Pointer, Mutable),
                  [Lprim(Pgetglobal toploop_ident, [], Loc_unknown)],
                  Loc_unknown);
    ap_args=[Lconst(Const_immstring key); lam];
    ap_tailcall=Default_tailcall;
    ap_inlined=Default_inline;
    ap_specialised=Default_specialise;
  }

let toploop_setvalue id lam = toploop_setvalue_key (toplevel_name id) lam

let toploop_setvalue_id id = toploop_setvalue id (Lvar id)

let close_toplevel_term lam =
  Ident.Set.fold (fun id l -> Llet(Strict, Pgenval, id,
                                  toploop_getvalue id, l))
                (free_variables lam) lam

let transl_toplevel_item ~ctx ~scopes item =
  match item.str_desc with
    Tstr_eval (expr, _)
  | Tstr_value(Nonrecursive, Value,
               [{vb_pat = {pat_desc=Tpat_any};vb_expr = expr}]) ->
      (* special compilation for toplevel "let _ = expr", so
         that Toploop can display the result of the expression.
         Otherwise, the normal compilation would result
         in a Lsequence returning unit. *)
      transl_exp ~ctx ~scopes expr
  | Tstr_value(_, (Macro | Static), _) ->
      Misc.fatal_error "Translmod.transl_toplevel_item"
  | Tstr_value(rec_flag, Value, pat_expr_list) ->
      let idents = let_bound_idents pat_expr_list in
      transl_let ~ctx ~scopes ~in_structure:true rec_flag pat_expr_list
        (make_sequence toploop_setvalue_id idents)
  | Tstr_typext(tyext) ->
      let idents =
        List.map (fun ext -> ext.ext_id) tyext.tyext_constructors
      in
      (* we need to use unique name in case of multiple
         definitions of the same extension constructor in the toplevel *)
      List.iter set_toplevel_unique_name idents;
        transl_type_extension ~ctx ~scopes item.str_env None tyext
          (make_sequence toploop_setvalue_id idents)
  | Tstr_exception ext ->
      set_toplevel_unique_name ext.tyexn_constructor.ext_id;
      toploop_setvalue ext.tyexn_constructor.ext_id
        (transl_extension_constructor ~scopes
           item.str_env None ext.tyexn_constructor)
  | Tstr_module {mb_id=None; mb_presence=Mp_present; mb_expr=modl} ->
      transl_module ~ctx ~scopes Tcoerce_none None modl
  | Tstr_module {mb_id=Some id; mb_presence=Mp_present; mb_expr=modl} ->
      (* we need to use the unique name for the module because of issues
         with "open" (PR#8133) *)
      set_toplevel_unique_name id;
      let lam = transl_module
                  ~ctx ~scopes:(enter_module_definition ~scopes id)
                  Tcoerce_none (Some(Pident id)) modl in
      toploop_setvalue id lam
  | Tstr_recmodule bindings ->
      let idents = List.filter_map (fun mb -> mb.mb_id) bindings in
      compile_recmodule ~scopes
        (fun id modl ->
           match id with
           | None ->
             transl_module ~ctx ~scopes Tcoerce_none None modl
           | Some id ->
             transl_module
               ~ctx ~scopes:(enter_module_definition ~scopes id)
               Tcoerce_none (Some (Pident id)) modl)
        bindings
        (make_sequence toploop_setvalue_id idents)
  | Tstr_class cl_list ->
      (* we need to use unique names for the classes because there might
         be a value named identically *)
      let (ids, class_bindings) = transl_class_bindings ~ctx ~scopes cl_list in
      List.iter set_toplevel_unique_name ids;
      Value_rec_compiler.compile_letrec class_bindings
        (make_sequence toploop_setvalue_id ids)
  | Tstr_include incl ->
      let ids = bound_value_identifiers incl.incl_type in
      let modl = incl.incl_mod in
      let mid = Ident.create_local "include" in
      let rec set_idents pos = function
        [] ->
          lambda_unit
      | id :: ids ->
          Lsequence(toploop_setvalue id
                      (Lprim(Pfield (pos, Pointer, Mutable),
                             [Lvar mid], Loc_unknown)),
                    set_idents (pos + 1) ids) in
      Llet(Strict, Pgenval, mid,
           transl_module ~ctx ~scopes Tcoerce_none None modl, set_idents 0 ids)
  | Tstr_primitive descr ->
      record_primitive descr.prim_val;
      lambda_unit
  | Tstr_open od ->
      let pure = pure_module od.open_expr in
      (* this optimization shouldn't be needed because Simplif would
          actually remove the [Llet] when it's not used.
          But since [scan_used_globals] runs before Simplif, we need to do
          it. *)
      begin match od.open_bound_items with
      | [] when pure = Alias -> lambda_unit
      | _ ->
          let ids = bound_value_identifiers od.open_bound_items in
          let mid = Ident.create_local "open" in
          let rec set_idents pos = function
              [] ->
                lambda_unit
            | id :: ids ->
                Lsequence(toploop_setvalue id
                            (Lprim(Pfield (pos, Pointer, Mutable),
                                  [Lvar mid], Loc_unknown)),
                          set_idents (pos + 1) ids)
          in
          Llet(pure, Pgenval, mid,
               transl_module ~ctx ~scopes Tcoerce_none None od.open_expr,
               set_idents 0 ids)
      end
  | Tstr_module ({mb_presence=Mp_absent}) ->
      lambda_unit
  | Tstr_modtype _
  | Tstr_type _
  | Tstr_class_type _
  | Tstr_attribute _ ->
      lambda_unit

let transl_toplevel_item_and_close ~ctx ~scopes itm =
  close_toplevel_term
    (transl_label_init (fun () -> transl_toplevel_item ~ctx ~scopes itm))

let transl_toplevel_definition ~ctx str =
  reset_labels ();
  Translprim.clear_used_primitives ();
  make_sequence
    (transl_toplevel_item_and_close ~ctx ~scopes:empty_scopes)
    str.str_items

(* Compile the initialization code for a packed library *)

let toplevel_macros_name id = Ident.unique_toplevel_name id ^ "$macros"

let toplevel_splice_failed_key = "*splice-failed*"

let toplevel_compile_time_idents = ref Ident.Set.empty

let toplevel_phrase_has_compile_time_part str =
  Env.get_unit_has_top_level_splice ()
  || has_compile_time_part str
  || Mtype.has_macro_components ~expand_aliases:false str.str_final_env
       (Mty_signature str.str_type)

let transl_toplevel_phrase str =
  reset_labels ();
  Translprim.clear_used_primitives ();
  let scopes = empty_scopes in
  let env = str.str_final_env in
  let report application loc code =
    let exn = Ident.create_local "exn" in
    Ltrywith
      (code, exn,
       Lsequence
         (Lapply { ap_func = toploop_getvalue_key toplevel_splice_failed_key;
                   ap_args =
                     [loc; Translquote.const (application : Location.t option)];
                   ap_loc = Loc_unknown; ap_tailcall = Default_tailcall;
                   ap_inlined = Default_inline;
                   ap_specialised = Default_specialise },
          Lprim (Praise Raise_reraise, [Lvar exn], Loc_unknown)))
  in
  let ctx =
    { (initial_context ()) with
      template_apps_mode = Tapps_items;
      template_splice_report = Some (template_splice_report_of report);
      unit_globals = toplevel_unit_globals }
  in
  let run_time_idents, compile_time_idents =
    List.fold_right
      (fun item (run, compile) ->
         match item with
         | Sig_value (id, vd, _) ->
             begin match vd.val_kind with
             | Val_prim _ -> run, compile
             | _ ->
                 if vd.val_macro = Static then run, id :: compile
                 else if vd.val_staging_level < 0 then begin
                   set_toplevel_unique_name id;
                   id :: run, id :: compile
                 end else id :: run, compile
             end
         | Sig_typext (id, ext, _, _) ->
             set_toplevel_unique_name id;
             if ext.ext_static then run, id :: compile
             else id :: run, compile
         | Sig_module (id, Mp_present, md, _, _) ->
             set_toplevel_unique_name id;
             id :: run,
             (if Mtype.has_macro_components env md.md_type
              then id :: compile else compile)
         | Sig_class (id, _, _, _) ->
             set_toplevel_unique_name id;
             id :: run, compile
         | Sig_module (_, Mp_absent, _, _, _)
         | Sig_type _ | Sig_modtype _ | Sig_class_type _ -> run, compile)
      str.str_type ([], [])
  in
  let run_term, bind_splice_thunks =
    with_splice_thunks ~ctx ~scopes
      ~report:(fun loc code ->
        report None (Translquote.const (loc : Location.t)) code)
      (fun ctx ->
         Translobj.transl_label_init (fun () ->
           match str.str_items with
           | [ { str_desc =
                   ( Tstr_eval (expr, _)
                   | Tstr_value (Nonrecursive, Value,
                                 [ { vb_pat = { pat_desc = Tpat_any };
                                     vb_expr = expr } ]) ) } ] ->
               transl_exp ~ctx ~scopes expr
           | _ ->
               transl_struct ~ctx ~scopes Loc_unknown [] Tcoerce_none None str
                 ~cont:(fun _ ->
                   make_sequence toploop_setvalue_id run_time_idents)))
  in
  let fill = Ident.create_local "*fill*" in
  let static =
    in_world ctx Compile_world @@ fun ctx ->
      transl_struct ~ctx ~scopes Loc_unknown [] Tcoerce_none None str
        ~cont:(fun _ ->
          Lsequence
            (make_sequence
               (fun id ->
                  toploop_setvalue_key (toplevel_macros_name id) (Lvar id))
               compile_time_idents,
             Lvar fill))
  in
  let static =
    Lambda.subst (fun _ _ env -> env)
      (Ident.Map.singleton fill
         (bind_splice_thunks ~others:!(ctx.application_fragments)
            (Translquote.quote_module_holes run_term)))
      static
  in
  let static =
    Ident.Set.fold
      (fun id lam ->
         let value =
           if Ident.Set.mem id !toplevel_compile_time_idents
           then toploop_getvalue_key (toplevel_macros_name id)
           else
             Misc.fatal_errorf "Translmod.transl_toplevel_phrase: %a"
               Ident.print id
         in
         Llet (Strict, Pgenval, id, value, lam))
      (free_variables static) static
  in
  toplevel_compile_time_idents :=
    List.fold_left (fun s id -> Ident.Set.add id s)
      !toplevel_compile_time_idents compile_time_idents;
  rename_unit_globals ctx static, run_term

let get_component = function
    None -> Lconst const_unit
  | Some id -> Lprim(Pgetglobal id, [], Loc_unknown)

let transl_package_flambda ~ctx component_names coercion =
  module_block_size component_names coercion,
  apply_coercion ~ctx Loc_unknown Strict coercion
    (Lprim(Pmakeblock(0, Immutable, None),
           List.map get_component component_names,
           Loc_unknown))

let transl_package ~ctx component_names target_name coercion =
  let components =
    Lprim(Pmakeblock(0, Immutable, None),
          List.map get_component component_names, Loc_unknown) in
  Lprim(Psetglobal target_name,
        [apply_coercion ~ctx Loc_unknown Strict coercion components],
        Loc_unknown)

let transl_store_package ~ctx component_names target_name coercion =
  let rec make_sequence fn pos arg =
    match arg with
      [] -> lambda_unit
    | hd :: tl -> Lsequence(fn pos hd, make_sequence fn (pos + 1) tl) in
  match coercion with
    Tcoerce_none ->
      (List.length component_names,
       make_sequence
         (fun pos id ->
           Lprim(Psetfield(pos, Pointer, Root_initialization),
                 [Lprim(Pgetglobal target_name, [], Loc_unknown);
                  get_component id],
                 Loc_unknown))
         0 component_names)
  | Tcoerce_structure (pos_cc_list, _id_pos_list) ->
      let components =
        Lprim(Pmakeblock(0, Immutable, None),
              List.map get_component component_names,
              Loc_unknown)
      in
      let blk = Ident.create_local "block" in
      (List.length pos_cc_list,
       Llet (Strict, Pgenval, blk,
             apply_coercion ~ctx Loc_unknown Strict coercion components,
             make_sequence
               (fun pos _id ->
                 Lprim(Psetfield(pos, Pointer, Root_initialization),
                       [Lprim(Pgetglobal target_name, [], Loc_unknown);
                        Lprim(Pfield (pos, Pointer, Mutable),
                              [Lvar blk], Loc_unknown)],
                       Loc_unknown))
               0 pos_cc_list))
  | _ -> assert false

let transl_implementation_flambda module_name str_cc =
  transl_implementation_flambda ~ctx:(initial_context ()) module_name str_cc

let transl_implementation module_name str_cc =
  transl_implementation ~ctx:(initial_context ()) module_name str_cc

let transl_store_phrases module_name str =
  transl_store_phrases ~ctx:(initial_context ()) module_name str

let transl_store_implementation module_name str_cc =
  transl_store_implementation ~ctx:(initial_context ()) module_name str_cc

let transl_toplevel_definition str =
  transl_toplevel_definition ~ctx:(initial_context ()) str

let transl_package_flambda component_names coercion =
  transl_package_flambda ~ctx:(initial_context ()) component_names coercion

let transl_package component_names target_name coercion =
  transl_package ~ctx:(initial_context ()) component_names target_name
    coercion

let transl_store_package component_names target_name coercion =
  transl_store_package ~ctx:(initial_context ()) component_names target_name
    coercion

(* Error report *)

open Format_doc
module Style = Misc.Style

let print_cycle ppf cycle =
  let print_ident ppf (x,_) = pp_print_string ppf (Ident.name x) in
  let pp_sep ppf () = fprintf ppf "@ -> " in
  fprintf ppf "%a%a%s"
    (pp_print_list ~pp_sep print_ident) cycle
    pp_sep ()
    (Ident.name @@ fst @@ List.hd cycle)

let rec collect_components = function
  | Pident id -> [Ident.name id]
  | Pdot (p, s) -> collect_components p @ [s]
  | Papply (p, _) -> collect_components p
  | Pextra_ty (p, _) -> collect_components p

let get_relative_path top_module path =
  let comps = collect_components path in
  let comps =
    match comps with
    | h :: (_ :: _ as t) when h = top_module -> t
    | _ -> comps
  in
  String.concat "." comps


let explanation_submsg (id, unsafe_info) =
  match unsafe_info with
  | Unnamed -> assert false (* can't be part of a cycle. *)
  | Unsafe {reason; loc; path} ->
      let print fmt =
        let printer =
          let top_module = Ident.name id in
          let guilty = get_relative_path top_module path in
          doc_printf fmt
            Style.inline_code top_module
            Style.inline_code guilty in
        Location.mkloc printer loc in
      match reason with
      | Unsafe_module_binding ->
          print "Module %a defines an unsafe module, %a ."
      | Unsafe_functor ->
          print "Module %a defines an unsafe functor, %a ."
      | Unsafe_typext ->
          print "Module %a defines an unsafe extension constructor, %a ."
      | Unsafe_non_function ->
          print "Module %a defines an unsafe value, %a ."

let report_error loc = function
  | Circular_dependency cycle ->
      let[@manual.ref "s:recursive-modules"] manual_ref = [ 12; 2 ] in
      Location.errorf ~loc ~sub:(List.map explanation_submsg cycle)
        "Cannot safely evaluate the definition of the following cycle@ \
         of recursively-defined modules:@ %a.@ \
         There are no safe modules in this cycle@ %a."
        print_cycle cycle Misc.print_see_manual manual_ref
  | Conflicting_inline_attributes ->
      Location.errorf "@[Conflicting %a attributes@]"
        Style.inline_code "inline"
  | Template_restriction msg ->
      Location.errorf ~loc "%a" Format_doc.pp_print_text msg
  | Static_quotes_local id ->
      Location.errorf ~loc
        "The quotations in this static binding capture %a,@ \
         a run-time name of the enclosing module or functor.@ \
         A static value's quotations may only name run-time values@ \
         of other compilation units (global values).@ \
         To close over local run-time names, use a generator (%a):@ \
         its environment is delivered wherever the generator is called."
        Style.inline_code (Ident.name id)
        Style.inline_code "$let[..]"

let () =
  Location.register_error_of_exn
    (function
      | Error (loc, err) -> Some (report_error loc err)
      | _ ->
        None
    )

let reset () =
  primitive_declarations := [];
  transl_store_subst := Ident.Map.empty;
  hole_variables := Ident.Map.empty;
  aliased_idents := Ident.empty;
  Env.reset_required_globals ();
  Translprim.clear_used_primitives ();
  toplevel_compile_time_idents := Ident.Set.empty
