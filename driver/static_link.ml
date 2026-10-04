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
open Compile_common

type generative_root =
  | Required
  | Given of string

type error =
  | Not_a_bytecode_object of string
  | Static_archive_not_found of string
  | Static_archives_inconsistent of Linkdeps.error
  | Static_runner_not_found of string
  | Static_link_failed of string
  | Macro_object_not_found of { file : string; unit_name : string }
  | Static_program_failed of
      { base : string; status : int; cut : string list }
  | Static_program_no_holes of { base : string; cut : string list }
  | Static_program_reported of
      { message : string; application : Location.t option }
  | Generative_unit of
      { unit : string; reason : Generativity.reason;
        root : generative_root; through : string list }

exception Error of Location.t * error

type layout =
  | Build_tree of string
  | Installed

let layout = lazy begin
  let dir = Filename.dirname Sys.executable_name in
  let probe = Filename.concat "compilerlibs" "ocamlcommon.cma" in
  if Sys.file_exists (Filename.concat dir probe)
  then Build_tree dir
  else Installed
end

let executable dir name = Filename.concat dir (name ^ Config.ext_exe)

let ocamlrun () =
  match Lazy.force layout with
  | Build_tree root -> executable (Filename.concat root "runtime") "ocamlrun"
  | Installed -> executable (Filename.dirname Sys.executable_name) "ocamlrun"

let static_runner () =
  match Lazy.force layout with
  | Build_tree root -> executable root "staticrun"
  | Installed -> executable (Filename.dirname Sys.executable_name) "staticrun"

let absolute f =
  if Filename.is_relative f then Filename.concat (Sys.getcwd ()) f else f

type object_file =
  | Object of Cmo_format.compilation_unit
  | Archive of Cmo_format.library

let read_object_file ~loc filename =
  let ic = open_in_bin filename in
  Misc.try_finally ~always:(fun () -> close_in ic)
    (fun () ->
       match
         let magic =
           really_input_string ic (String.length Config.cmo_magic_number)
         in
         seek_in ic (input_binary_int ic);
         if magic = Config.cmo_magic_number then
           Object (input_value ic : Cmo_format.compilation_unit)
         else if magic = Config.cma_magic_number then
           Archive (input_value ic : Cmo_format.library)
         else raise (Error (loc, Not_a_bytecode_object filename))
       with
       | file -> file
       | exception (End_of_file | Failure _ | Sys_error _) ->
           raise (Error (loc, Not_a_bytecode_object filename)))

let units_of_file = function
  | Object cu -> [ cu ]
  | Archive lib -> lib.Cmo_format.lib_units

let read_compunits ~loc filename =
  units_of_file (read_object_file ~loc filename)

let read_compunit ~loc filename =
  match read_compunits ~loc filename with
  | [ cu ] -> cu
  | _ -> raise (Error (loc, Not_a_bytecode_object filename))

let used_units compunit =
  Symtable.required_compunits compunit.Cmo_format.cu_reloc
  @ compunit.Cmo_format.cu_required_compunits
  |> List.map (fun (Cmo_format.Compunit name) -> name)

let macro_units_of compunit =
  List.filter
    (fun name -> Filename.check_suffix name "$macros")
    (used_units compunit)

let check_link_order ~loc files =
  let ldeps = Linkdeps.create ~complete:false in
  List.iter
    (fun filename ->
       List.iter
         (fun cu ->
            let Cmo_format.Compunit compunit = cu.Cmo_format.cu_name in
            Linkdeps.add ldeps ~filename ~compunit ~provides:[compunit]
              ~requires:(used_units cu))
         (List.rev (read_compunits ~loc filename)))
    (List.rev files);
  Option.iter
    (fun err -> raise (Error (loc, Static_archives_inconsistent err)))
    (Linkdeps.check ldeps)

let macro_object_closure ~loc roots =
  let seen = Hashtbl.create 8 in
  let objects = ref [] in
  let rec visit name =
    if not (Hashtbl.mem seen name) then begin
      Hashtbl.add seen name ();
      let file = Unit_info.normalize name ^ ".cmo" in
      match Load_path.find_normalized file with
      | exception Not_found ->
          raise (Error (loc, Macro_object_not_found
                               { file;
                                 unit_name =
                                   Filename.chop_suffix name "$macros" }))
      | path ->
          List.iter visit (macro_units_of (read_compunit ~loc path));
          objects := path :: !objects
    end
  in
  List.iter visit roots;
  List.rev !objects

let select_units ~loc ~static_cmo ~own ~files ~macro_objects =
  let name cu = let Cmo_format.Compunit n = cu.Cmo_format.cu_name in n in
  let table = Hashtbl.create 64 in
  List.iter
    (fun (_, file) ->
       List.iter (fun cu -> Hashtbl.replace table (name cu) cu)
         (units_of_file file))
    files;
  List.iter
    (fun path ->
       let cu = read_compunit ~loc path in
       Hashtbl.replace table (name cu) cu)
    macro_objects;
  let generative =
    Generativity.generative
      (Hashtbl.fold
         (fun n cu l -> (n, cu.Cmo_format.cu_generativity) :: l)
         table [])
  in
  let reached = Hashtbl.create 64 in
  let queue = Queue.create () in
  let found = ref None in
  let reach root from n =
    if not (Hashtbl.mem reached n) then begin
      Hashtbl.add reached n (root, from);
      if Option.is_none !found then
        found :=
          Option.map (fun (_, reason) -> (n, reason))
            (List.find_opt (fun (u, _) -> String.equal u n) generative);
      Queue.add n queue
    end
  in
  let close () =
    while not (Queue.is_empty queue) do
      let n = Queue.pop queue in
      match Hashtbl.find_opt table n with
      | None -> ()
      | Some cu ->
          let root, _ = Hashtbl.find reached n in
          List.iter (reach root (Some n)) (used_units cu)
    done
  in
  List.iter (reach Required None)
    (used_units own @ used_units (read_compunit ~loc static_cmo));
  close ();
  List.iter
    (fun (filename, file) ->
       match file with
       | Object cu -> reach (Given filename) None (name cu); close ()
       | Archive _ -> ())
    files;
  match !found with
  | Some (unit, reason) ->
      let root, _ = Hashtbl.find reached unit in
      let rec chain n acc =
        match Hashtbl.find reached n with
        | _, None -> acc
        | _, Some p -> chain p (p :: acc)
      in
      raise (Error (loc, Generative_unit
                           { unit; reason; root; through = chain unit [] }))
  | None ->
      List.map
        (fun (filename, file) ->
           match file with
           | Object _ -> (filename, None)
           | Archive lib ->
               let members =
                 List.filter (fun cu -> Hashtbl.mem reached (name cu))
                   lib.Cmo_format.lib_units
               in
               (filename, Some (lib, members)))
        files

let write_archive src dst lib units =
  let ic = open_in_bin src in
  Misc.try_finally ~always:(fun () -> close_in ic) @@ fun () ->
  let oc = open_out_bin dst in
  Misc.try_finally ~always:(fun () -> close_out oc) @@ fun () ->
  output_string oc Config.cma_magic_number;
  output_binary_int oc 0;
  let units =
    List.map
      (fun cu ->
         seek_in ic cu.Cmo_format.cu_pos;
         let cu_pos = pos_out oc in
         Misc.copy_file_chunk ic oc cu.Cmo_format.cu_codesize;
         let cu_debug =
           if cu.Cmo_format.cu_debug = 0 then 0
           else begin
             seek_in ic cu.Cmo_format.cu_debug;
             let pos = pos_out oc in
             Misc.copy_file_chunk ic oc cu.Cmo_format.cu_debugsize;
             pos
           end
         in
         let cu_hint =
           if cu.Cmo_format.cu_hint = 0 then 0
           else begin
             seek_in ic cu.Cmo_format.cu_hint;
             let pos = pos_out oc in
             Misc.copy_file_chunk ic oc cu.Cmo_format.cu_hintsize;
             pos
           end
         in
         { cu with Cmo_format.cu_pos; cu_debug; cu_hint })
      units
  in
  let pos_toc = pos_out oc in
  output_value oc { lib with Cmo_format.lib_units = units };
  seek_out oc (String.length Config.cma_magic_number);
  output_binary_int oc pos_toc

let cut_archive static_prefix i = Printf.sprintf "%s-%d.cma" static_prefix i

let static_objfiles ~loc ~static_prefix ~own =
  let static_cmo = static_prefix ^ ".cmo" in
  let own_unit = read_compunit ~loc own in
  let own_name = let Cmo_format.Compunit n = own_unit.Cmo_format.cu_name in n in
  let resolve f =
    if Filename.is_implicit f then
      match Load_path.find f with
      | file -> file
      | exception Not_found ->
          raise (Error (loc, Static_archive_not_found f))
    else f
  in
  let static_use = List.rev_map resolve !Clflags.static_use in
  check_link_order ~loc static_use;
  let files = List.map (fun f -> (f, read_object_file ~loc f)) static_use in
  let macro_objects =
    macro_object_closure ~loc
      (List.filter (fun name -> not (String.equal name own_name))
         (macro_units_of own_unit
          @ macro_units_of (read_compunit ~loc static_cmo)))
  in
  let selected =
    select_units ~loc ~static_cmo ~own:own_unit ~files ~macro_objects in
  let cut = ref [] in
  let objects =
    List.filter_map
      (fun (filename, selection) ->
         match selection with
         | None -> Some filename
         | Some ({ Cmo_format.lib_dllibs = []; _ }, []) -> None
         | Some (lib, members)
           when List.compare_lengths members lib.Cmo_format.lib_units = 0 ->
             Some filename
         | Some (lib, members) ->
             let copy = cut_archive static_prefix (List.length !cut + 1) in
             write_archive filename copy lib members;
             cut := copy :: !cut;
             Some copy)
      selected
  in
  (List.map absolute (objects @ macro_objects @ [ own; static_cmo ]),
   List.rev !cut)

let read_reply file =
  if not (Sys.file_exists file) then None
  else
    In_channel.with_open_bin file (fun ic ->
        match input_value ic with
        | reply -> Some reply
        | exception (End_of_file | Failure _) -> None)

let remove_kept_archives kept ~from =
  let rec remove i =
    let file = cut_archive kept i in
    if Sys.file_exists file then begin remove_file file; remove (i + 1) end
  in
  remove from

let remove_kept kept =
  remove_file (kept ^ ".cmo");
  remove_file (kept ^ "-macros.cmo");
  remove_file (kept ^ ".objs");
  remove_kept_archives kept ~from:1

let keep_for_inspection ~static_prefix ~own ~kept objs ~cut =
  let kept_cut = List.mapi (fun i _ -> cut_archive kept (i + 1)) cut in
  let moves =
    (static_prefix ^ ".cmo", kept ^ ".cmo")
    :: (own, kept ^ "-macros.cmo")
    :: List.combine cut kept_cut
  in
  List.iter (fun (file, copy) -> Sys.rename file copy) moves;
  remove_kept_archives kept ~from:(List.length cut + 1);
  let objs =
    List.map
      (fun file ->
         match List.assoc_opt file moves with
         | Some copy -> absolute copy
         | None -> file)
      objs
  in
  Misc.output_to_file_via_temporary ~mode:[Open_binary] (kept ^ ".objs")
    (fun _ oc -> output_value oc (objs : string list));
  kept_cut

let run_static_program ~loc ~static_prefix ~own ~kept objs ~cut =
  let objs_file = static_prefix ^ ".objs"
  and link_file = static_prefix ^ ".linkerr"
  and failure_file = static_prefix ^ ".err"
  and holes_file = static_prefix ^ ".holes" in
  Out_channel.with_open_bin objs_file
    (fun oc -> output_value oc (objs : string list));
  let runner = static_runner () in
  if not (Sys.file_exists runner) then
    raise (Error (loc, Static_runner_not_found runner));
  let status =
    Sys.command
      (Filename.quote_command (ocamlrun ())
         [runner; objs_file; link_file; failure_file; holes_file])
  in
  let failed loc error = remove_kept kept; raise (Error (loc, error)) in
  let failed_keeping error =
    raise (Error (loc, error (keep_for_inspection ~static_prefix ~own ~kept
                                objs ~cut)))
  in
  match read_reply link_file, read_reply failure_file, status with
  | Some (msg : string), _, _ -> failed loc (Static_link_failed msg)
  | None, Some { Static_report.loc = rloc; message; application }, _ ->
      let rloc = if rloc = Location.none then loc else rloc in
      failed rloc (Static_program_reported { message; application })
  | None, None, 0 ->
      (match read_reply holes_file with
       | Some (holes : Lambda.lambda array) -> remove_kept kept; holes
       | None ->
           failed_keeping
             (fun cut -> Static_program_no_holes { base = kept; cut }))
  | None, None, status ->
      failed_keeping
        (fun cut -> Static_program_failed { base = kept; status; cut })

let with_run_directory prefix f =
  let prefix = absolute prefix in
  let name = Filename.basename prefix ^ "$static" in
  let dir =
    Filename.temp_dir ~temp_dir:(Filename.dirname prefix) name ".tmp"
  in
  let remove () =
    match Sys.readdir dir with
    | files ->
        Array.iter (fun file -> remove_file (Filename.concat dir file)) files;
        (try Sys.rmdir dir with Sys_error _ -> ())
    | exception Sys_error _ -> ()
  in
  Misc.try_finally ~always:remove (fun () -> f (Filename.concat dir name))

let should_emit_macros_object ~has_object =
  match !Clflags.macros_object with
  | Clflags.Macros_object_none -> false
  | Clflags.Macros_object_auto -> has_object
  | Clflags.Macros_object_always -> true

let simplify_compile_time lam =
  Misc.protect_refs [ Misc.R (Clflags.native_code, false) ]
    (fun () -> Simplif.simplify_lambda lam)

type macros_object = {
  prefix : string;
  mutable written : string option;
}

let with_macros_object info f =
  let mo =
    { prefix = Unit_info.prefix info.target ^ "$macros"; written = None }
  in
  Misc.try_finally
    ~exceptionally:(fun () -> Option.iter remove_file mo.written)
    (fun () ->
       let result = f mo in
       Option.iter (fun file -> Sys.rename file (mo.prefix ^ ".cmo"))
         mo.written;
       result)

let compile_time_code ~native ~run_time ~write i
      Typedtree.{structure; coercion; _} =
  let source_file = Unit_info.human_source_file i.target in
  let obj, static =
    Profile.(record transl)
      (fun () ->
         Translmod.transl_compile_time_code ~native ~run_time
           (Unit_info.modname i.target) (structure, coercion) ~source_file)
      ()
  in
  let static =
    Option.map
      (fun ((prog : Lambda.program), term) ->
         let code =
           prog.code
           |> print_if i.ppf_dump Clflags.dump_rawstatic Printlambda.lambda
           |> simplify_compile_time
           |> print_if i.ppf_dump Clflags.dump_static Printlambda.lambda
         in
         { prog with code }, term)
      static
  in
  let dump_object flag lam =
    if write then ignore (print_if i.ppf_dump flag Printlambda.lambda lam);
    lam
  in
  let code =
    obj.Lambda.code
    |> dump_object Clflags.dump_rawmacros_object
    |> simplify_compile_time
    |> dump_object Clflags.dump_macros_object
  in
  { obj with code }, static

let temporary_macros_object mo =
  let file = mo.prefix ^ ".cmo" in
  let temp, oc =
    Filename.open_temp_file ~mode:[Open_binary] ~perms:0o666
      ~temp_dir:(Filename.dirname file) (Filename.basename file) ".tmp"
  in
  mo.written <- Some temp;
  oc

let emit_macros_object mo i (prog : Lambda.program) =
  let oc = temporary_macros_object mo in
  Misc.try_finally ~always:(fun () -> close_out oc)
    (fun () ->
       Emit_cmo.to_channel oc
         ~source_file:(Unit_info.human_source_file i.target)
         ~prefix:mo.prefix ~required_globals:prog.required_globals
         prog.code)

let copy_macros_object mo file =
  let oc = temporary_macros_object mo in
  Misc.try_finally ~always:(fun () -> close_out oc)
    (fun () ->
       output_string oc (In_channel.with_open_bin file In_channel.input_all))

let fixed_module ~bound env mty lam =
  let open Lambda in
  let rec expand mty =
    match Mtype.scrape env mty with
    | Types.Mty_alias p ->
        (match Env.find_module p env with
         | md -> expand md.Types.md_type
         | exception Not_found -> mty)
    | mty -> mty
  in
  let components mty =
    match expand mty with
    | Types.Mty_signature sg ->
        Some (List.filter Includemod.is_runtime_component sg)
    | _ -> None
  in
  let rec module_path vars lam =
    match lam with
    | Lvar id -> Ident.Map.find_opt id vars
    | Lprim (Pgetglobal id, [], _) ->
        (match Env.find_module (Path.Pident id) env with
         | md -> Some md.Types.md_type
         | exception Not_found -> None)
    | Lprim (Pfield (k, _, _), [m], _) ->
        (match Option.bind (module_path vars m) components with
         | Some comps ->
             (match List.nth_opt comps k with
              | Some (Types.Sig_module (_, _, md, _, _)) -> Some md.Types.md_type
              | _ -> None)
         | None -> None)
    | _ -> None
  in
  let rec fixed vars mty lam =
    Option.is_some (module_path vars lam)
    || (match lam with
        | Lconst _ -> true
        | Llet (_, _, id, e, body) ->
            let vars =
              match module_path vars e with
              | Some mty -> Ident.Map.add id mty vars
              | None -> vars
            in
            fixed vars mty body
        | Lsequence (_, e) -> fixed vars mty e
        | Lletrec (_, body) -> fixed vars mty body
        | Lprim (Pmakeblock (_, Immutable, _), fields, _) ->
            (match components mty with
             | Some comps when List.compare_lengths comps fields = 0 ->
                 List.for_all2
                   (fun comp field ->
                      match comp with
                      | Types.Sig_module (_, _, md, _, _) ->
                          fixed vars md.Types.md_type field
                      | _ -> true)
                   comps fields
             | _ -> false)
        | _ -> false)
  in
  fixed bound mty lam

let decide_unpacks generativity pending ~structure ~run_time ~holes =
  match pending with
  | [] -> generativity
  | _ ->
      let locs = Translquote.hole_locations run_time in
      let bound = Generativity.module_bindings structure in
      List.fold_left
        (fun g (p : Generativity.pending) ->
           let fixed = ref false in
           Array.iteri
             (fun i loc ->
                match loc with
                | Debuginfo.Scoped_location.Loc_known { loc; _ }
                  when loc = p.Generativity.pend_loc ->
                    if fixed_module ~bound p.pend_env p.pend_mty holes.(i)
                    then
                      fixed := true
                | _ -> ())
             locs;
           if !fixed then g else Generativity.spliced g)
        generativity pending

let run_compile_time_code mo ~write i (obj : Lambda.program)
      (static : Lambda.program) =
  let source_file = Unit_info.human_source_file i.target in
  let loc = Location.in_file source_file in
  let prefix = Unit_info.prefix i.target in
  Profile.(record ~accumulate:true generate)
    (fun () ->
       with_run_directory prefix @@ fun static_prefix ->
       let object_prefix =
         Filename.concat (Filename.dirname static_prefix)
           (Filename.basename mo.prefix)
       in
       let own = object_prefix ^ ".cmo" in
       Emit_cmo.to_cmo ~source_file ~prefix:object_prefix
         ~required_globals:obj.required_globals obj.code;
       Emit_cmo.to_cmo ~source_file ~prefix:static_prefix
         ~required_globals:static.required_globals static.code;
       let objs, cut = static_objfiles ~loc ~static_prefix ~own in
       let holes =
         run_static_program ~loc ~static_prefix ~own
           ~kept:(prefix ^ "$static") objs ~cut
       in
       if write then copy_macros_object mo own;
       holes)
    ()

let implementation ~native macros_object i typed ~generativity ~fallback
    ~finish =
  let compile_time_part =
    Translmod.has_compile_time_part typed.Typedtree.structure in
  let has_object =
    compile_time_part
    || Mtype.has_macro_components ~expand_aliases:false
         typed.Typedtree.structure.str_final_env
         (Types.Mty_signature typed.Typedtree.signature)
  in
  let run = Env.get_unit_has_top_level_splice () || compile_time_part in
  let write = should_emit_macros_object ~has_object in
  if run then begin
    match compile_time_code ~native ~run_time:true ~write i typed with
    | _, None -> assert false
    | obj, Some (static, run_time) ->
        let holes = run_compile_time_code macros_object ~write i obj static in
        let generativity, pending = generativity in
        let generativity =
          decide_unpacks generativity pending
            ~structure:typed.Typedtree.structure
            ~run_time:run_time.Lambda.code ~holes
        in
        ignore
          (print_if i.ppf_dump Clflags.dump_holes
             (fun ppf lam ->
                Printlambda.lambda ppf (Translquote.number_holes lam))
             run_time.Lambda.code);
        finish ~generativity
          { run_time with
            Lambda.code = Translquote.fill_holes run_time.Lambda.code holes }
  end else begin
    if write then begin
      let obj, _ = compile_time_code ~native ~run_time:false ~write i typed in
      emit_macros_object macros_object i obj
    end;
    let generativity =
      match generativity with
      | g, [] -> g
      | g, _ -> Generativity.spliced g
    in
    fallback ~generativity
  end

let signal_name = function
  | 1 -> Some "SIGHUP"   | 2 -> Some "SIGINT"   | 3 -> Some "SIGQUIT"
  | 4 -> Some "SIGILL"   | 6 -> Some "SIGABRT"  | 7 -> Some "SIGBUS"
  | 8 -> Some "SIGFPE"   | 9 -> Some "SIGKILL"  | 11 -> Some "SIGSEGV"
  | 13 -> Some "SIGPIPE" | 14 -> Some "SIGALRM" | 15 -> Some "SIGTERM"
  | 24 -> Some "SIGXCPU" | 25 -> Some "SIGXFSZ"
  | _ -> None

let describe_cut ppf = function
  | [] -> ()
  | cut ->
      Format_doc.fprintf ppf ",@ with the archives cut down for it, %a"
        (Format_doc.pp_print_list ~pp_sep:(fun ppf () -> Format_doc.fprintf ppf ",@ ")
           Style.inline_code)
        cut

let describe_status status =
  if status > 128 && status < 128 + 64 then
    let n = status - 128 in
    Printf.sprintf "was killed by signal %i%s" n
      (match signal_name n with None -> "" | Some s -> " (" ^ s ^ ")")
  else Printf.sprintf "exited with code %i" status

let report_error loc = function
  | Not_a_bytecode_object file ->
      Location.errorf ~loc "%a is not a bytecode object file."
        Style.inline_code file
  | Static_archive_not_found f ->
      Location.errorf ~loc
        "Cannot find %a (given to -static-use) in the load path."
        Style.inline_code f
  | Static_archives_inconsistent err ->
      Location.errorf ~loc "%a"
        (Linkdeps.report_error_doc ~print_filename:Location.Doc.filename)
        err
  | Static_runner_not_found file ->
      Location.errorf ~loc
        "Cannot find %a,@ the static-program runner built with the \
         compiler."
        Style.inline_code file
  | Static_link_failed msg ->
      Location.errorf ~loc
        "Linking this unit's compile-time part failed:@ %s\
       @ The implementation of a unit that compile-time code uses\
       @ must be given to %a, and so must the library of the C stubs\
       @ that it calls."
        msg
        Style.inline_code "-static-use"
  | Macro_object_not_found { file; unit_name } ->
      Location.errorf ~loc
        "Cannot find %a, which holds the compile-time definitions of %a."
        Style.inline_code file Style.inline_code unit_name
  | Static_program_failed { base; status; cut } ->
      Location.errorf ~loc
        "Compile-time evaluation failed:@ the static program %s.@ \
         Its object %a,@ the compile-time object of the unit %a@ \
         and the object list %a%a@ were kept for inspection."
        (describe_status status)
        Style.inline_code (base ^ ".cmo")
        Style.inline_code (base ^ "-macros.cmo")
        Style.inline_code (base ^ ".objs")
        describe_cut cut
  | Static_program_no_holes { base; cut } ->
      Location.errorf ~loc
        "Compile-time evaluation ended before the code of the splices \
         was complete.\
       @ The static program exited with status 0 before writing it;\
       @ compile-time code calling %a would do this.\
       @ Its object %a,@ the compile-time object of the unit %a\
       @ and the object list %a%a\
       @ were kept for inspection."
        Style.inline_code "exit"
        Style.inline_code (base ^ ".cmo")
        Style.inline_code (base ^ "-macros.cmo")
        Style.inline_code (base ^ ".objs")
        describe_cut cut
  | Static_program_reported { message; application } ->
      Location.errorf ~loc
        ~sub:(Option.to_list (Option.map Compile_time_failure.application
                                application))
        "%s" message
  | Generative_unit { unit; reason; root; through } ->
      Location.errorf ~loc
        "The unit %a cannot be used by compile-time code (%a):\
       @ it %a.\
       @ Compile-time code would run an instance of the unit of its own,\
       @ whose types may differ from those of the program's.\
       @ %t"
        Style.inline_code unit
        Style.inline_code "-static-use"
        (Format_doc.pp_print_list
           ~pp_sep:(fun ppf () -> Format_doc.fprintf ppf ",@ ")
           Format_doc.pp_print_string)
        (Generativity.describe reason)
        (fun ppf ->
           match root, through with
           | Required, _ ->
               Format_doc.fprintf ppf
                 "The compile-time part of this unit requires it %s."
                 (Generativity.describe_through through)
           | Given file, [] ->
               Format_doc.fprintf ppf
                 "The file %a, given as an object, is loaded whole,@ \
                  and holds it."
                 Style.inline_code file
           | Given file, first :: rest ->
               Format_doc.fprintf ppf
                 "The file %a, given as an object, is loaded whole,@ \
                  and its unit %a requires it %s."
                 Style.inline_code file
                 Style.inline_code first
                 (Generativity.describe_through rest))

let () =
  Location.register_error_of_exn
    (function
      | Error (loc, err) -> Some (report_error loc err)
      | _ -> None)
