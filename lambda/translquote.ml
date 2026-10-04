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

open Misc
open Lambda
open Debuginfo

let combinator field = lazy (transl_prim "CamlinternalQuote" field)

let apply (lazy ap_func) ap_args =
  Lapply { ap_func; ap_args;
           ap_loc = Scoped_location.Loc_unknown;
           ap_tailcall = Default_tailcall;
           ap_inlined = Default_inline;
           ap_specialised = Default_specialise }

module Identifier = struct
  let rename = combinator "Identifier.rename"
  let empty = combinator "Identifier.empty"
  let free_var = combinator "Identifier.free_var"
  let new_scope = combinator "Identifier.new_scope"
  let closed_scope = combinator "Identifier.closed_scope"
  let merge_free_vars = combinator "Identifier.merge_free_vars"
  let check = combinator "Identifier.check"

end

module InternalVar = struct
  let counter = ref 0
  let fresh_name () =
    incr counter;
    Printf.ksprintf Ident.create_local "translquoteInternalVar_%d" !counter
end

let const : 'a. 'a -> lambda = fun x ->
  try (Obj.magic (CamlinternalLam.const x) : lambda)
  with Invalid_argument msg -> fatal_error msg

let mkblock ?(tag=0) args =
  match args with
  | [] | [ _ ] -> Lprim (Pmakeblock (tag, Immutable, None), args, Loc_unknown)
  | _ ->
      let binds =
        List.map (fun a -> (InternalVar.fresh_name (), a)) args
      in
      List.fold_right
        (fun (x, a) body -> Llet (Strict, Pgenval, x, a, body))
        binds
        (Lprim (Pmakeblock (tag, Immutable, None),
                List.map (fun (x, _) -> Lvar x) binds, Loc_unknown))

let none = const None
let nil = const []
let some x = mkblock [x]
let cons hd tl = mkblock [hd; tl]
let list f l = List.fold_right (fun x -> cons (f x)) l nil
let pair x y = mkblock [x; y]
let fst ?(typ=Pointer) args =
  Lprim (Pfield (0, typ, Immutable), [args], Loc_unknown)
let snd ?(typ=Pointer) args =
  Lprim(Pfield (1, typ, Immutable), [args], Loc_unknown)

let merge fvs1 fvs2 = apply Identifier.merge_free_vars [fvs1; fvs2]

let seq e1 e2 = Lsequence (e1, e2)

let fresh_name = InternalVar.fresh_name

let bind e f =
  let x = fresh_name () in
  Llet (Strict, Pgenval, x, e, f (Lvar x))

let pair_bind e f =
  let x = fresh_name () in
  let a = fst (Lvar x) in
  let b = snd (Lvar x) in
  Llet(Strict, Pgenval, x, e, f a b)

let ( >>> ) = bind
let ( %>> ) = pair_bind

let gensym x body =
  Llet (Strict, Pgenval, x, apply Identifier.rename [const x], body)

let check x = apply Identifier.check [x]

let empty _ = Lazy.force Identifier.empty
let free_var id = apply Identifier.free_var [Lvar id]

let scope kind vars e = apply kind [vars; Lambda.thunk (fresh_name ()) e]

let variables vars = list (fun x -> Lvar x) vars
let new_scope vars e = scope Identifier.new_scope (variables vars) e
let apply_scope vars e = scope Identifier.new_scope vars e
let closed_scope vars e = scope Identifier.closed_scope (variables vars) e

let finish ~tag args fvs = seq (check fvs) (pair (mkblock ~tag args) fvs)

let in_binder_scope vars e k = new_scope vars e %>> k

let rec bind_terms f g items k =
  match items with
  | [] -> k nil (empty ())
  | x :: rest ->
      f x %>> fun c fvs ->
      bind_terms f g rest @@ fun cs fvsr ->
      merge fvs fvsr >>> fun m ->
      k (cons (g x c) cs) m

let rec quote_lambda lam =
  let tag = Obj.(tag (repr lam)) in
  match lam with
  | Lvar id | Lmutvar id ->
      finish ~tag [Lvar id] (free_var id)
  | Lconst _ as cst -> pair (const cst) (empty ())
  | Lapply lapp ->
      quote_lambda_apply lapp %>> fun c fvs -> finish ~tag [c] fvs
  | Lfunction lfunction ->
      quote_lfunction lfunction %>> fun c fvs -> finish ~tag [c] fvs
  | Llet (lk, vk, id, e1, e2) ->
      term e1 %>> fun c1 fvs1 ->
        in_binder_scope [id] (term e2) @@ fun c2 fvs2 ->
          merge fvs1 fvs2 >>> fun fvs ->
            finish ~tag [const lk; const vk; Lvar id; c1; c2] fvs
  | Lmutlet (vk, id, e1, e2) ->
      term e1 %>> fun c1 fvs1 ->
        in_binder_scope [id] (term e2) @@ fun c2 fvs2 ->
          merge fvs1 fvs2 >>> fun fvs ->
            finish ~tag [const vk; Lvar id; c1; c2] fvs
  | Lletrec (binds, e) ->
      let params = List.map (fun {id; _} -> id) binds in
      bind_terms (fun {def; _} -> new_scope params (quote_lfunction def))
        (fun {id; _} c -> pair (Lvar id) c) binds @@ fun defs fvsd ->
      new_scope params (term e) %>> fun c fvs1 ->
      merge fvsd fvs1 >>> fun fvs ->
      finish ~tag [defs; c] fvs
  | Lprim (p, es, loc) ->
      bind_terms term (fun _ c -> c) es @@ fun cs fvs ->
      finish ~tag [const p; cs; const loc] fvs
  | Lswitch (e, sw, loc) ->
      term e %>> fun c fvs1 ->
        quote_lambda_switch sw %>> fun sw fvs2 ->
        merge fvs1 fvs2 >>> fun fvs ->
          finish ~tag [c; sw; const loc] fvs
  | Lstringswitch (e, cases, eopt, loc) ->
      term e %>> fun c fvs1 ->
      bind_terms (fun (_, e) -> term e)
        (fun (str, _) c -> pair (const str) c) cases @@ fun cs fvsc ->
      merge fvs1 fvsc >>> fun fvs2 ->
      (match eopt with
       | None -> finish ~tag [c; cs; none; const loc] fvs2
       | Some d ->
           term d %>> fun cd fvsd ->
           merge fvs2 fvsd >>> fun fvs ->
           finish ~tag [c; cs; some cd; const loc] fvs)
  | Lstaticraise (i, es) ->
      bind_terms term (fun _ c -> c) es @@ fun cs fvs ->
      finish ~tag [const i; cs] fvs
  | Lstaticcatch (e1, (i, ids), e2) ->
      let vars = List.map (fun (id, _) -> id) ids in
      term e1 %>> fun c1 fvs1 ->
      in_binder_scope vars (term e2) @@ fun c2 fvs2 ->
      merge fvs1 fvs2 >>> fun fvs ->
      finish ~tag
        [c1;
         pair (const i)
           (list (fun (id, vk) -> pair (Lvar id) (const vk)) ids);
         c2]
        fvs
  | Ltrywith (e1, id, e2) ->
      term e1 %>> fun c1 fvs1 ->
        in_binder_scope [id] (term e2) @@ fun c2 fvs2 ->
          merge fvs1 fvs2 >>> fun fvs ->
            finish ~tag [c1; Lvar id; c2] fvs
  | Lifthenelse (e1, e2, e3) ->
      term e1 %>> fun c1 fvs1 ->
        term e2 %>> fun c2 fvs2 ->
          term e3 %>> fun c3 fvs3 ->
            merge (merge fvs1 fvs2) fvs3 >>> fun fvs ->
              finish ~tag [c1; c2; c3] fvs
  | Lsequence (e1, e2)
  | Lwhile (e1, e2) ->
      term e1 %>> fun c1 fvs1 ->
        term e2 %>> fun c2 fvs2 ->
          merge fvs1 fvs2 >>> fun fvs ->
            finish ~tag [c1; c2] fvs
  | Lfor (id, e1, e2, dir, e3) ->
      term e1 %>> fun c1 fvs1 ->
        term e2 %>> fun c2 fvs2 ->
          in_binder_scope [id] (term e3) @@ fun c3 fvs3 ->
            merge (merge fvs1 fvs2) fvs3 >>> fun fvs ->
              finish ~tag [Lvar id; c1; c2; const dir; c3] fvs
  | Lassign (id, e) ->
      term e %>> fun c fvs1 ->
        merge (free_var id) fvs1 >>> fun fvs ->
          finish ~tag [Lvar id; c] fvs
  | Lsend (mk, e1, e2, es, loc) ->
      term e1 %>> fun c1 fvs1 ->
        term e2 %>> fun c2 fvs2 ->
          merge fvs1 fvs2 >>> fun fvs3 ->
            bind_terms term (fun _ c -> c) es @@ fun cs fvse ->
            merge fvs3 fvse >>> fun fvs ->
            finish ~tag [const mk; c1; c2; cs; const loc] fvs
  | Levent (e, _)
  | Lifused (_, e) -> term e %>> fun c fvs -> seq (check fvs) (pair c fvs)
  | Lsplice sp -> splice_contents sp

and quote_lfunction { kind; params; return; body; attr; loc } =
  let vars = List.map (fun (x, _) -> x) params in
  in_binder_scope vars (term body) @@ fun c fvs ->
    pair (mkblock [const kind;
                   list (fun (i, k) -> pair (Lvar i) (const k)) params;
                   const return;
                   c;
                   const attr;
                   const loc])
      fvs
and quote_lambda_apply { ap_func; ap_args; ap_loc; ap_tailcall;
                         ap_inlined; ap_specialised } =
  term ap_func %>> fun c1 fvs1 ->
  bind_terms term (fun _ c -> c) ap_args @@ fun cs fvsa ->
  merge fvs1 fvsa >>> fun fvs ->
  let args = [c1; cs;
              const ap_loc;
              const ap_tailcall;
              const ap_inlined;
              const ap_specialised] in
  pair (mkblock args) fvs

and quote_lambda_switch { sw_numconsts; sw_consts; sw_numblocks;
                          sw_blocks; sw_failaction } =
  let case (i, _) c = pair (const i) c in
  bind_terms (fun (_, e) -> term e) case sw_consts @@ fun cs_consts fvs1 ->
  bind_terms (fun (_, e) -> term e) case sw_blocks @@ fun cs_blocks fvs2 ->
  merge fvs1 fvs2 >>> fun fvsc ->
  let build fail fvs =
    pair (mkblock [const sw_numconsts;
                   cs_consts;
                   const sw_numblocks;
                   cs_blocks;
                   fail])
      fvs
  in
  match sw_failaction with
  | None -> build none fvsc
  | Some d ->
      term d %>> fun cd fvsd ->
      merge fvsc fvsd >>> fun fvs ->
      build (some cd) fvs

and term t = quote_lambda t

let in_source_order lam build =
  let renamed = ref Ident.Set.empty in
  let binders = ref [] and splices = ref [] in
  let used = ref Ident.Set.empty in
  let enter scope id =
    let s = fresh_name () in
    let fresh = not (Ident.Set.mem id !renamed) in
    renamed := Ident.Set.add id !renamed;
    binders := (id, fresh, s, scope) :: !binders;
    Some s
  in
  let rec map scope lam =
    let in_function scope { kind; params; return; body; attr; loc } =
      let scope =
        List.fold_left (fun scope (x, _) -> enter scope x) scope params
      in
      lfunction' ~kind ~params ~return ~body:(map scope body) ~attr ~loc
    in
    match lam with
    | Lsplice sp ->
        let c = fresh_name () in
        splices := (c, scope, sp) :: !splices;
        Option.iter (fun s -> used := Ident.Set.add s !used) scope;
        Lsplice { sp_code = Lvar c; sp_args = []; sp_loc = sp.sp_loc }
    | Lfunction fn -> Lfunction (in_function scope fn)
    | Llet (lk, vk, id, e1, e2) ->
        let e1 = map scope e1 in
        Llet (lk, vk, id, e1, map (enter scope id) e2)
    | Lmutlet (vk, id, e1, e2) ->
        let e1 = map scope e1 in
        Lmutlet (vk, id, e1, map (enter scope id) e2)
    | Lletrec (binds, e) ->
        let scope =
          List.fold_left (fun scope { id; _ } -> enter scope id) scope binds
        in
        let binds =
          List.map (fun b -> { b with def = in_function scope b.def }) binds
        in
        Lletrec (binds, map scope e)
    | Lstaticcatch (e1, (i, ids), e2) ->
        let e1 = map scope e1 in
        let scope =
          List.fold_left (fun scope (x, _) -> enter scope x) scope ids
        in
        Lstaticcatch (e1, (i, ids), map scope e2)
    | Ltrywith (e1, id, e2) ->
        let e1 = map scope e1 in
        Ltrywith (e1, id, map (enter scope id) e2)
    | Lfor (id, e1, e2, dir, e3) ->
        let e1 = map scope e1 in
        let e2 = map scope e2 in
        Lfor (id, e1, e2, dir, map (enter scope id) e3)
    | _ -> shallow_map (map scope) lam
  in
  let lam = map None lam in
  let position (_, _, sp) =
    match sp.sp_loc with
    | Loc_known { loc; _ } -> loc.loc_start.pos_cnum
    | Loc_unknown -> -1
  in
  let in_order =
    List.stable_sort (fun s s' -> Int.compare (position s) (position s'))
      (List.rev !splices)
  in
  let bind_splice (c, scope, sp) body =
    let contents = splice_contents sp in
    let contents =
      match scope with
      | None -> contents
      | Some s -> apply_scope (Lvar s) contents
    in
    Llet (Strict, Pgenval, c, contents, body)
  in
  let scope_of = function
    | Some s -> Lvar s
    | None -> nil
  in
  let bind_binder body (id, fresh, s, scope) =
    let body =
      if not (Ident.Set.mem s !used) then body
      else begin
        Option.iter (fun s -> used := Ident.Set.add s !used) scope;
        Llet (Strict, Pgenval, s, cons (Lvar id) (scope_of scope), body)
      end
    in
    if fresh then gensym id body else body
  in
  List.fold_left bind_binder
    (List.fold_right bind_splice in_order (build lam)) !binders

let quote_expression lam = in_source_order lam quote_lambda

let closed code = pair code (empty ())

let rec quote_access closing lam =
  let tag = Obj.(tag (repr lam)) in
  match lam with
  | Lvar id | Lmutvar id ->
      begin match Ident.Map.find_opt id closing with
      | Some param -> pair (mkblock ~tag [Lvar param]) (free_var param)
      | None -> pair (mkblock ~tag [const id]) (empty ())
      end
  | Lprim (p, es, loc) ->
      bind_terms (quote_access closing) (fun _ c -> c) es @@ fun cs fvs ->
      pair (mkblock ~tag [const p; cs; const loc]) fvs
  | Lsplice sp -> splice_contents sp
  | Lconst _ ->
      pair (const lam) (empty ())
  | _ ->
      Misc.fatal_error "Translquote.quote_access: not a run-time access"

let close_freshened params body_of =
  let params = Ident.Set.filter (fun r -> not (Ident.global r)) params in
  let subst =
    Ident.Set.fold (fun r m -> Ident.Map.add r (Ident.rename r) m)
      params Ident.Map.empty
  in
  let fresh r = Ident.Map.find r subst in
  let bind r body = Llet (Strict, Pgenval, fresh r, const r, body) in
  (Ident.Set.fold bind params) @@
    body_of (fun lam -> Lambda.rename subst lam)
      (List.map fresh (Ident.Set.elements params))

let transl_close_quotation _loc params body =
  close_freshened params @@ fun rename fresh_vars ->
  new_scope fresh_vars
    (rename body %>> fun c fvs -> seq (check fvs) (pair c fvs))

let rec rename_quoted subst lam =
  let renamed id = Option.value (Ident.Map.find_opt id subst) ~default:id in
  match lam with
  | Lvar id -> Lvar (renamed id)
  | Lmutvar id -> Lmutvar (renamed id)
  | Lassign (id, e) -> Lassign (renamed id, rename_quoted subst e)
  | Lsplice _ -> lam
  | _ -> Lambda.shallow_map (rename_quoted subst) lam

let close_quoted closing lam =
  if Ident.Map.is_empty closing then lam else rename_quoted closing lam

let transl_close_function _loc params body =
  let params = Ident.Set.filter (fun r -> not (Ident.global r)) params in
  let originals = Ident.Set.elements params in
  let subst =
    List.fold_left (fun m r -> Ident.Map.add r (Ident.rename r) m)
      Ident.Map.empty originals
  in
  let fresh_vars = List.map (fun r -> Ident.Map.find r subst) originals in
  let body = body subst in
  let code =
    fst (closed_scope fresh_vars
           (body %>> fun c fvs -> seq (check fvs) (pair c fvs)))
  in
  (originals, fresh_vars, code)


let hole_contents { sp_code; sp_args } =
  match sp_args with
  | [] -> sp_code
  | _ ->
      Lapply { ap_func = sp_code;
               ap_args = List.map const sp_args;
               ap_loc = Loc_unknown;
               ap_tailcall = Default_tailcall;
               ap_inlined = Default_inline;
               ap_specialised = Default_specialise }

let rec remove_events lam =
  match lam with
  | Levent (lam, _) -> remove_events lam
  | Lsplice _ -> lam
  | _ -> shallow_map remove_events lam

let map_holes f lam =
  let n = ref 0 in
  let rec map lam =
    match lam with
    | Lsplice sp -> let i = !n in incr n; f i sp
    | _ -> shallow_map map lam
  in
  let lam = map lam in
  lam, !n

let quote_module_holes lam =
  let holes = ref [] in
  let _, _ =
    map_holes
      (fun i sp ->
         holes := (i, Ident.create_local "*hole*", sp) :: !holes;
         Lsplice sp)
      (remove_events lam)
  in
  let position (i, _, sp) =
    match sp.sp_loc with
    | Loc_known { loc; _ } -> loc.loc_start.pos_cnum, i
    | Loc_unknown -> -1, i
  in
  let in_source_order =
    List.sort (fun h h' -> Stdlib.compare (position h) (position h')) !holes
  in
  List.fold_right
    (fun (_, c, sp) body -> Llet (Strict, Pgenval, c, hole_contents sp, body))
    in_source_order
    (Lprim (Pmakeblock (0, Mutable, None),
            List.rev_map (fun (_, c, _) -> Lvar c) !holes, Loc_unknown))

let hole_locations lam =
  let locs = ref [] in
  let _, count =
    map_holes (fun i sp -> locs := (i, sp.sp_loc) :: !locs; Lsplice sp) lam
  in
  let a = Array.make count Debuginfo.Scoped_location.Loc_unknown in
  List.iter (fun (i, loc) -> a.(i) <- loc) !locs;
  a

let number_holes lam =
  let number i sp =
    Lsplice { sp with sp_code = Lsequence (Lconst (const_int i), sp.sp_code) }
  in
  let lam, _ = map_holes number lam in
  lam

let fill_holes lam (contents : lambda array) =
  let lam, _ =
    map_holes (fun i _ -> Lambda.fresh_static_labels contents.(i)) lam
  in
  lam

let module_builder lam =
  let rec wrap_holes lam =
    match lam with
    | Lsplice ({ sp_code; sp_args = []; _ } as sp) ->
        Lsplice { sp with sp_code = closed sp_code }
    | Lsplice ({ sp_args; _ } as sp) ->
        let params = List.map Ident.rename sp_args in
        Lsplice
          { sp_code =
              lfunction ~kind:Curried
                ~params:(List.map (fun p -> p, Pgenval) params)
                ~return:Pgenval ~attr:default_function_attribute
                ~loc:Loc_unknown
                ~body:(closed (splice_contents { sp with sp_args = params }));
            sp_args;
            sp_loc = sp.sp_loc }
    | _ -> shallow_map wrap_holes lam
  in
  let lam =
    Lambda.subst (fun _ _ env -> env) ~freshen_bound_variables:true
      Ident.Map.empty lam
  in
  let lam = wrap_holes (remove_events lam) in
  in_source_order lam @@ fun lam ->
  quote_lambda lam %>> fun c fvs -> seq (check fvs) c
