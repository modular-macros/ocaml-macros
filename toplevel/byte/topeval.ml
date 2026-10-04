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

(* The interactive toplevel loop *)

open Format
open Misc
open Parsetree
open Types
open Typedtree
open Outcometree
open Topcommon
module String = Misc.Stdlib.String

(* The table of toplevel value bindings and its accessors *)

let toplevel_value_bindings : Obj.t String.Map.t ref = ref String.Map.empty

let getvalue name =
  try
    String.Map.find name !toplevel_value_bindings
  with Not_found ->
    fatal_error (name ^ " unbound at toplevel")

let setvalue name v =
  toplevel_value_bindings := String.Map.add name v !toplevel_value_bindings

let implementation_label = ""

(* To print values *)

module EvalBase = struct

  let eval_ident id =
    if Ident.global id then begin
      let name = Ident.name id in
      let global =
        if Ident.persistent id
        then Symtable.Global.Glob_compunit (Cmo_format.Compunit name)
        else Symtable.Global.Glob_predef (Cmo_format.Predef_exn name)
      in
      try
        Symtable.get_global_value global
      with Symtable.Error (Undefined_global _) ->
        raise (Undefined_global name)
    end else begin
      let name = Translmod.toplevel_name id in
      try
        String.Map.find name !toplevel_value_bindings
      with Not_found ->
        raise (Undefined_global name)
    end

end

include Topcommon.MakeEvalPrinter(EvalBase)

(* Load in-core and execute a lambda term *)

let may_trace = ref false (* Global lock on tracing *)

let load_lambda ?(check_reloc = ignore) ppf lam =
  if !Clflags.dump_rawlambda then fprintf ppf "%a@." Printlambda.lambda lam;
  let slam = Simplif.simplify_lambda lam in
  if !Clflags.dump_lambda then fprintf ppf "%a@." Printlambda.lambda slam;
  let instrs, can_free = Bytegen.compile_phrase slam in
  if !Clflags.dump_instr then
    fprintf ppf "%a@."
    Printinstr.instrlist instrs;
  let (code, reloc, events) =
    Emitcode.to_memory instrs
  in
  check_reloc reloc;
  let initial_symtable = Symtable.current_state() in
  Symtable.patch_object code reloc;
  Symtable.check_global_initialized reloc;
  Symtable.update_global_table();
  let initial_bindings = !toplevel_value_bindings in
  let bytecode, closure = Meta.reify_bytecode code [| events |] None in
  match
    may_trace := true;
    closure ()
  with
  | retval ->
    may_trace := false;
    if can_free then Meta.release_bytecode bytecode;

    Result retval
  | exception x ->
    may_trace := false;
    record_backtrace ();
    if can_free then Meta.release_bytecode bytecode;

    toplevel_value_bindings := initial_bindings; (* PR#6211 *)
    Symtable.restore_state initial_symtable;
    Exception x

(* Print the outcome of an evaluation *)

let pr_item =
  Out_type.print_items
    (fun env -> function
      | Sig_value(id, ({val_kind = Val_reg; val_type} as vd), _) ->
          let name =
            match vd.val_macro with
            | Asttypes.Static -> Translmod.toplevel_macros_name id
            | Asttypes.Value | Asttypes.Macro -> Translmod.toplevel_name id
          in
          Some (outval_of_value env (getvalue name) val_type)
      | _ -> None
    )

type failed_splice = Location.t * Location.t option

exception Compile_time_eval_raised of failed_splice option * exn

exception Compile_time_eval_exited of failed_splice option

exception Generative_unit_required of
    string * Generativity.reason * string list

let () =
  let at_phrase = function
    | Some (loc, _) -> loc
    | None -> Location.in_file !Location.input_name
  in
  let application = function
    | Some (_, Some loc) -> [Compile_time_failure.application loc]
    | Some (_, None) | None -> []
  in
  Location.register_error_of_exn
    (function
      | Compile_time_eval_raised (splice, exn) ->
          Some
            (Location.errorf ~loc:(at_phrase splice)
               ~sub:(application splice) "%s"
               (Compile_time_failure.message
                  (if splice = None then "this phrase" else "this splice")
                  exn))
      | Compile_time_eval_exited splice ->
          Some
            (Location.errorf ~loc:(at_phrase splice)
               ~sub:(application splice)
               "Compile-time evaluation of %s called %a."
               (if splice = None then "this phrase" else "this splice")
               Style.inline_code "exit")
      | Generative_unit_required (unit, reason, through) ->
          Some
            (Location.errorf ~loc:(at_phrase None)
               "The unit %a cannot be used by compile-time code:\
              @ it %a.\
              @ Compile-time code would run an instance of the unit of \
                its own,\
              @ whose types may differ from those of the program's.\
              @ The compile-time part of this phrase requires it %s."
               Style.inline_code unit
               (Format_doc.pp_print_list
                  ~pp_sep:(fun ppf () -> Format_doc.fprintf ppf ",@ ")
                  Format_doc.pp_print_string)
               (Generativity.describe reason)
               (Generativity.describe_through through))
      | _ -> None)

exception Exit_called

let catching_exit f =
  let called = ref false in
  let domain_local_at_exit = !do_domain_local_at_exit in
  do_domain_local_at_exit := (fun () -> called := true; raise Exit_called);
  let result =
    Fun.protect
      ~finally:(fun () -> do_domain_local_at_exit := domain_local_at_exit)
      f
  in
  result, !called

let static_units_loaded : (string, Generativity.t * string list) Hashtbl.t =
  Hashtbl.create 16

let static_units_refused :
  (string, Generativity.t * (string * Generativity.reason * string list))
    Hashtbl.t =
  Hashtbl.create 16

let static_unit_name name =
  let suffix = Translmod.static_unit_suffix in
  if Filename.check_suffix name suffix
  then Some (Filename.chop_suffix name suffix)
  else None

let refusal_through u (unit, reason, between) =
  (unit, reason, if String.equal u unit then [] else u :: between)

let static_requirement_refusal names =
  List.find_map
    (fun n ->
       Option.bind (static_unit_name n) (fun u ->
         Option.map (fun (_, refusal) -> refusal_through u refusal)
           (Hashtbl.find_opt static_units_refused u)))
    names

let check_static_requirements reloc =
  Option.iter
    (fun (unit, reason, through) ->
       raise (Generative_unit_required (unit, reason, through)))
    (static_requirement_refusal
       (List.map Symtable.Compunit.name (Symtable.required_compunits reloc)))

let run_static_lambda ppf slam =
  let splice = ref None in
  setvalue Translmod.toplevel_splice_failed_key
    (Obj.repr (fun (loc : Location.t) (application : Location.t option) ->
                 splice := Some (loc, application)));
  match
    catching_exit
      (fun () -> load_lambda ~check_reloc:check_static_requirements ppf slam)
  with
  | _, true -> raise (Compile_time_eval_exited !splice)
  | Result holes, false -> (Obj.obj holes : Lambda.lambda array)
  | Exception Sys.Break, false -> raise Sys.Break
  | Exception exn, false -> raise (Compile_time_eval_raised (!splice, exn))

let translate_phrase ppf str =
  if not (Translmod.toplevel_phrase_has_compile_time_part str) then
    Translmod.transl_toplevel_definition str
  else
    let static, term = Translmod.transl_toplevel_phrase str in
    Translmod.close_toplevel_term
      (Translquote.fill_holes term (run_static_lambda ppf static))

(* Execute a toplevel phrase *)

let execute_phrase print_outcome ppf phr =
  match phr with
  | Ptop_def sstr ->
      let oldenv = !toplevel_env in
      Env.set_unit_has_top_level_splice false;
      let (str, sg', newenv) = typecheck_phrase ppf oldenv sstr in
      let initial_bindings = !toplevel_value_bindings in
      let lam = translate_phrase ppf str in
      Warnings.check_fatal ();
      begin try
        toplevel_env := newenv;
        let res = load_lambda ppf lam in
        begin match res with
        | Result _ -> ()
        | Exception _ -> toplevel_value_bindings := initial_bindings
        end;
        let out_phr =
          match res with
          | Result v ->
              if print_outcome then
                Printtyp.wrap_printing_env ~error:false oldenv (fun () ->
                  match str.str_items with
                  | [] -> Ophr_signature []
                  | _ ->
                      match find_eval_phrase str with
                      | Some (exp, _, _) ->
                        let outv = outval_of_value newenv v exp.exp_type in
                        let ty =
                          Out_type.prepare_for_printing [exp.exp_type];
                          Out_type.tree_of_typexp Type_scheme exp.exp_type
                        in
                        Ophr_eval (outv, ty)
                      | None -> Ophr_signature (pr_item oldenv sg'))
              else Ophr_signature []
          | Exception exn ->
              toplevel_env := oldenv;
              if exn = Out_of_memory then Gc.full_major();
              let outv =
                outval_of_value !toplevel_env (Obj.repr exn) Predef.type_exn
              in
              Ophr_exception (exn, outv)
        in
        begin match out_phr with
        | Ophr_signature [] -> ()
        | _ ->
            Location.separate_new_message ppf;
            !print_out_phrase ppf out_phr;
        end;
        if Printexc.backtrace_status ()
        then begin
          match !backtrace with
            | None -> ()
            | Some b ->
                Location.separate_new_message ppf;
                pp_print_string ppf b;
                pp_print_flush ppf ();
                backtrace := None;
        end;
        begin match out_phr with
        | Ophr_eval (_, _) | Ophr_signature _ -> true
        | Ophr_exception _ -> false
        end
      with x ->
        toplevel_env := oldenv; raise x
      end
  | Ptop_dir {pdir_name = {Location.txt = dir_name}; pdir_arg } ->
      try_run_directive ppf dir_name pdir_arg

let execute_phrase print_outcome ppf phr =
  try execute_phrase print_outcome ppf phr
  with exn ->
    Warnings.reset_fatal ();
    raise exn


(* Additional directives for the bytecode toplevel only *)

open Cmo_format

(* Loading files *)

exception Load_failed

let check_consistency ppf filename cu =
  try Env.import_crcs ~source:filename cu.cu_imports
  with Persistent_env.Consistbl.Inconsistency {
      unit_name = name;
      inconsistent_source = user;
      original_source = auth;
    } ->
    fprintf ppf "@[<hv 0>The files %s@ and %s@ \
                 disagree over interface %s@]@."
            user auth name;
    raise Load_failed

(* This is basically Dynlink.Bytecode.run with no digest *)
let load_compunit ic filename ppf compunit =
  check_consistency ppf filename compunit;
  seek_in ic compunit.cu_pos;
  let code =
    Bigarray.Array1.create Bigarray.Char Bigarray.c_layout compunit.cu_codesize
  in
  match In_channel.really_input_bigarray ic code 0 compunit.cu_codesize with
    | None -> raise End_of_file
    | Some () -> ();
  let initial_symtable = Symtable.current_state() in
  Symtable.patch_object code compunit.cu_reloc;
  Symtable.update_global_table();
  let events =
    if compunit.cu_debug = 0 then [| |]
    else begin
      seek_in ic compunit.cu_debug;
      [| input_value ic |]
    end in
  begin try
    may_trace := true;
    let _bytecode, closure = Meta.reify_bytecode code events None in
    ignore (closure ());
    may_trace := false;
  with exn ->
    record_backtrace ();
    may_trace := false;
    Symtable.restore_state initial_symtable;
    print_exception_outcome ppf exn;
    raise Load_failed
  end

let report_corrupt ppf name =
  fprintf ppf
    "File %s is corrupt or truncated: it is not a readable bytecode \
     object file.@." name;
  false

let static_unit_requirements cu =
  List.map Symtable.Compunit.name
    (Symtable.required_compunits cu.cu_reloc @ cu.cu_required_compunits)

let static_refusals units =
  let marks tbl = Hashtbl.fold (fun n (g, _) l -> (n, g) :: l) tbl [] in
  let generative =
    Generativity.generative
      (marks static_units_loaded @ marks static_units_refused
       @ List.map
           (fun cu -> (Symtable.Compunit.name cu.cu_name, cu.cu_generativity))
           units)
  in
  let in_file = Hashtbl.create 16 in
  List.iter
    (fun cu -> Hashtbl.replace in_file (Symtable.Compunit.name cu.cu_name) cu)
    units;
  let memo = Hashtbl.create 16 in
  let rec refusal u =
    match Hashtbl.find_opt memo u with
    | Some r -> r
    | None ->
        Hashtbl.replace memo u None;
        let r =
          match List.assoc_opt u generative with
          | Some reason -> Some (u, reason, [])
          | None ->
              match Hashtbl.find_opt static_units_refused u with
              | Some (_, refusal) -> Some refusal
              | None ->
                  match Hashtbl.find_opt in_file u with
                  | None -> None
                  | Some cu ->
                      List.find_map
                        (fun r -> Option.map (refusal_through r) (refusal r))
                        (static_unit_requirements cu)
        in
        Hashtbl.replace memo u r;
        r
  in
  refusal

let toplevel_units = ref Misc.Stdlib.String.Set.empty

let is_twin name = Filename.check_suffix name "$macros"

let compile_time_name name =
  if Misc.Stdlib.String.Set.mem name !toplevel_units || is_twin name
  then name
  else name ^ Translmod.static_unit_suffix

let for_compile_time cu =
  let rename (Compunit name) = Compunit (compile_time_name name) in
  let rename_reloc (reloc, pos) =
    (match reloc with
     | Reloc_getcompunit u -> Reloc_getcompunit (rename u)
     | Reloc_setcompunit u -> Reloc_setcompunit (rename u)
     | (Reloc_literal _ | Reloc_getpredef _ | Reloc_primitive _) as r -> r),
    pos
  in
  { cu with
    cu_reloc = List.map rename_reloc cu.cu_reloc;
    cu_required_compunits = List.map rename cu.cu_required_compunits }

let report_static_refusal ppf name n (unit, reason, between) =
  fprintf ppf
    "Cannot load %s for compile-time code:@ the unit %s \
     %a.@ Compile-time code would run an \
     instance of the unit of its own,@ whose types may \
     differ from those of the program's.@ %s@."
    name unit
    (Format.pp_print_list
       ~pp_sep:(fun ppf () -> Format.fprintf ppf ",@ ")
       Format.pp_print_string)
    (Generativity.describe reason)
    (if String.equal n unit then "The file holds it."
     else
       Printf.sprintf "Its unit %s requires it %s." n
         (Generativity.describe_through between))

let as_loaded ppf name cu =
  let n = Symtable.Compunit.name cu.cu_name in
  if not (is_twin n) then cu
  else begin
    let cu = for_compile_time cu in
    match static_requirement_refusal (static_unit_requirements cu) with
    | None -> cu
    | Some refusal ->
        report_static_refusal ppf name n refusal;
        raise Load_failed
  end

type load = {
  mutable given_file : string;
  mutable current : String.Set.t;
  mutable twins_loaded : String.Set.t;
}

let make_current load filename names =
  load.given_file <- filename;
  load.current <-
    String.Set.of_list (List.map (fun name -> name ^ "$macros") names)

let loads load n =
  let loaded =
    Symtable.is_global_defined (Symtable.Global.Glob_compunit (Compunit n))
  in
  if is_twin n then
    not (String.Set.mem n load.twins_loaded)
    && (String.Set.mem n load.current || not loaded)
  else Option.is_none (static_unit_name n) && not loaded

let unit_file load n =
  let file = n ^ ".cmo" in
  let beside =
    if not (String.Set.mem n load.current) then []
    else if Filename.basename load.given_file = load.given_file then [""]
    else [Filename.dirname load.given_file]
  in
  try Some (Misc.find_in_path_normalized beside file) with Not_found ->
  try Some (Load_path.find_normalized file) with Not_found -> None

let rec load_file_for load ~given recursive ppf name =
  let filename =
    try Some (Load_path.find name) with Not_found -> None
  in
  match filename with
  | None -> fprintf ppf "Cannot find file %s.@." name; false
  | Some filename ->
      let ic = open_in_bin filename in
      Misc.try_finally
        ~always:(fun () -> close_in ic)
        (fun () -> really_load_file load ~given recursive ppf name filename ic)

and load_macros_twin load ppf compunit_name =
  let name = Symtable.Compunit.name compunit_name in
  let twin = name ^ "$macros" in
  if not (is_twin name) && loads load twin then
    match unit_file load twin with
    | None -> ()
    | Some file ->
        if not (load_file_for load ~given:false true ppf file)
        then raise Load_failed

and really_load_file load ~given recursive ppf name filename ic =
  try
    let buffer =
      really_input_string ic (String.length Config.cmo_magic_number)
    in
    if buffer = Config.cmo_magic_number then begin
      let compunit_pos = input_binary_int ic in  (* Go to descriptor *)
      seek_in ic compunit_pos;
      let cu : compilation_unit = input_value ic in
      let n = Symtable.Compunit.name cu.cu_name in
      if given then make_current load filename [n];
      if is_twin n then
        load.twins_loaded <- String.Set.add n load.twins_loaded;
      let cu = as_loaded ppf name cu in
      if recursive then
        List.iter
          (fun (reloc, _) -> match reloc with
            | Reloc_getcompunit (Compunit req) when loads load req ->
                begin match unit_file load req with
                | None -> ()
                | Some file ->
                    if not (load_file_for load ~given:false recursive ppf file)
                    then raise Load_failed
                end
            | Reloc_getcompunit _
            | Reloc_literal _ | Reloc_getpredef _ | Reloc_setcompunit _
            | Reloc_primitive _ -> ()
          )
          cu.cu_reloc;
      load_compunit ic filename ppf cu;
      load_macros_twin load ppf cu.cu_name;
      true
    end else
      if buffer = Config.cma_magic_number then begin
        let toc_pos = input_binary_int ic in  (* Go to table of contents *)
        seek_in ic toc_pos;
        let lib = (input_value ic : library) in
        List.iter
          (fun dllib ->
            let name = Dll.extract_dll_name dllib in
            try Dll.open_dlls Dll.For_execution [name]
            with Failure reason ->
              fprintf ppf
                "Cannot load required shared library %s.@.Reason: %s.@."
                name reason;
              raise Load_failed)
          lib.lib_dllibs;
        let names =
          List.map (fun cu -> Symtable.Compunit.name cu.cu_name) lib.lib_units
        in
        if given then make_current load filename names;
        load.twins_loaded <-
          String.Set.union load.twins_loaded
            (String.Set.of_list (List.filter is_twin names));
        List.iter
          (fun cu -> load_compunit ic filename ppf (as_loaded ppf name cu))
          lib.lib_units;
        List.iter (fun cu -> load_macros_twin load ppf cu.cu_name)
          lib.lib_units;
        true
      end else begin
        fprintf ppf "File %s is not a bytecode object file.@." name;
        false
      end
  with
  | Load_failed -> false
  | End_of_file | Failure _ | Sys_error _ -> report_corrupt ppf name

let load_file recursive ppf name =
  let load =
    { given_file = ""; current = String.Set.empty;
      twins_loaded = String.Set.empty }
  in
  load_file_for load ~given:true recursive ppf name

let load_static_file ppf name =
  match Load_path.find name with
  | exception Not_found ->
      fprintf ppf "Cannot find file %s.@." name; false
  | filename ->
      let ic = open_in_bin filename in
      Misc.try_finally ~always:(fun () -> close_in ic) @@ fun () ->
      try
        let buffer =
          really_input_string ic (String.length Config.cmo_magic_number)
        in
        let archive = buffer = Config.cma_magic_number in
        let units =
          if buffer = Config.cmo_magic_number then begin
            let compunit_pos = input_binary_int ic in
            seek_in ic compunit_pos;
            [ (input_value ic : compilation_unit) ]
          end
          else if archive then begin
            let toc_pos = input_binary_int ic in
            seek_in ic toc_pos;
            let lib = (input_value ic : library) in
            List.iter
              (fun dllib ->
                 let name = Dll.extract_dll_name dllib in
                 try Dll.open_dlls Dll.For_execution [name]
                 with Failure reason ->
                   fprintf ppf
                     "Cannot load required shared library %s.@.\
                      Reason: %s.@." name reason;
                   raise Load_failed)
              lib.lib_dllibs;
            lib.lib_units
          end
          else begin
            fprintf ppf "File %s is not a bytecode object file.@." name;
            raise Load_failed
          end
        in
        let refusal = static_refusals units in
        List.iter
          (fun cu ->
             let n = Symtable.Compunit.name cu.cu_name in
             match refusal n with
             | Some r ->
                 Hashtbl.replace static_units_refused n (cu.cu_generativity, r);
                 if not archive then begin
                   report_static_refusal ppf name n r;
                   raise Load_failed
                 end
             | None ->
                 load_compunit ic filename ppf (for_compile_time cu);
                 Hashtbl.replace static_units_loaded n
                   (cu.cu_generativity, static_unit_requirements cu))
          units;
        true
      with
      | Load_failed -> false
      | End_of_file | Failure _ | Sys_error _ -> report_corrupt ppf name

let init () =
  let crc_intfs = Symtable.init_toplevel() in
  Compmisc.init_path ();
  Env.import_crcs ~source:Sys.executable_name crc_intfs;
  toplevel_units :=
    Misc.Stdlib.String.Set.of_list (List.map fst crc_intfs)
