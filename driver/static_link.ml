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

type error =
  | Not_a_bytecode_object of string
  | Static_runner_not_found of string
  | Static_link_failed of string
  | Macro_object_not_found of { file : string; unit_name : string }
  | Static_program_failed of { base : string; status : int }
  | Static_program_no_holes of { base : string }
  | Static_program_reported of string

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

let read_compunit ~loc filename =
  let ic = open_in_bin filename in
  Misc.try_finally ~always:(fun () -> close_in ic)
    (fun () ->
       match
         let magic = String.length Config.cmo_magic_number in
         if really_input_string ic magic <> Config.cmo_magic_number then
           raise (Error (loc, Not_a_bytecode_object filename));
         seek_in ic (input_binary_int ic);
         (input_value ic : Cmo_format.compilation_unit)
       with
       | cu -> cu
       | exception (End_of_file | Failure _ | Sys_error _) ->
           raise (Error (loc, Not_a_bytecode_object filename)))

let macro_units_of compunit =
  List.filter_map
    (function
      | (Cmo_format.Reloc_getcompunit (Cmo_format.Compunit name), _)
        when Filename.check_suffix name "$macros" -> Some name
      | _ -> None)
    compunit.Cmo_format.cu_reloc

let macro_object_closure ~loc roots =
  let seen = Hashtbl.create 8 and order = ref [] in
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
          let cu = read_compunit ~loc path in
          List.iter visit (macro_units_of cu);
          order := path :: !order
    end
  in
  List.iter visit roots;
  List.rev !order

let static_objfiles ~loc ~static_prefix ~own =
  let static_cmo = static_prefix ^ ".cmo" in
  let own_unit = read_compunit ~loc own in
  let own_name = let Cmo_format.Compunit n = own_unit.Cmo_format.cu_name in n in
  List.map absolute
    (macro_object_closure ~loc
       (List.filter (fun name -> not (String.equal name own_name))
          (macro_units_of own_unit
           @ macro_units_of (read_compunit ~loc static_cmo)))
     @ [ own; static_cmo ])

let read_reply file =
  if not (Sys.file_exists file) then None
  else
    In_channel.with_open_bin file (fun ic ->
        match input_value ic with
        | reply -> Some reply
        | exception (End_of_file | Failure _) -> None)

let remove_kept kept =
  remove_file (kept ^ ".cmo");
  remove_file (kept ^ "-macros.cmo");
  remove_file (kept ^ ".objs")

let keep_for_inspection ~static_prefix ~own ~kept objs =
  let moves =
    [ (static_prefix ^ ".cmo", kept ^ ".cmo"); (own, kept ^ "-macros.cmo") ]
  in
  List.iter (fun (file, copy) -> Sys.rename file copy) moves;
  let objs =
    List.map
      (fun file ->
         match List.assoc_opt file moves with
         | Some copy -> absolute copy
         | None -> file)
      objs
  in
  Misc.output_to_file_via_temporary ~mode:[Open_binary] (kept ^ ".objs")
    (fun _ oc -> output_value oc (objs : string list))

let run_static_program ~loc ~static_prefix ~own ~kept objs =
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
    keep_for_inspection ~static_prefix ~own ~kept objs;
    raise (Error (loc, error))
  in
  match read_reply link_file, read_reply failure_file, status with
  | Some (msg : string), _, _ -> failed loc (Static_link_failed msg)
  | None, Some ((rloc, msg) : Static_report.failure), _ ->
      let rloc = if rloc = Location.none then loc else rloc in
      failed rloc (Static_program_reported msg)
  | None, None, 0 ->
      (match read_reply holes_file with
       | Some (holes : Lambda.lambda array) -> remove_kept kept; holes
       | None -> failed_keeping (Static_program_no_holes { base = kept }))
  | None, None, status ->
      failed_keeping (Static_program_failed { base = kept; status })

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

let simplify_compile_time lam =
  Misc.protect_refs [ Misc.R (Clflags.native_code, false) ]
    (fun () -> Simplif.simplify_lambda lam)

let should_emit_macros_object ~has_object =
  match !Clflags.macros_object with
  | Clflags.Macros_object_none -> false
  | Clflags.Macros_object_auto -> has_object
  | Clflags.Macros_object_always -> true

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
       let objs = static_objfiles ~loc ~static_prefix ~own in
       let holes =
         run_static_program ~loc ~static_prefix ~own
           ~kept:(prefix ^ "$static") objs
       in
       if write then copy_macros_object mo own;
       holes)
    ()

let implementation ~native macros_object i typed ~fallback ~finish =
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
        ignore
          (print_if i.ppf_dump Clflags.dump_holes
             (fun ppf lam ->
                Printlambda.lambda ppf (Translquote.number_holes lam))
             run_time.Lambda.code);
        finish
          { run_time with
            Lambda.code = Translquote.fill_holes run_time.Lambda.code holes }
  end else begin
    if write then begin
      let obj, _ = compile_time_code ~native ~run_time:false ~write i typed in
      emit_macros_object macros_object i obj
    end;
    fallback ()
  end

let signal_name = function
  | 1 -> Some "SIGHUP"   | 2 -> Some "SIGINT"   | 3 -> Some "SIGQUIT"
  | 4 -> Some "SIGILL"   | 6 -> Some "SIGABRT"  | 7 -> Some "SIGBUS"
  | 8 -> Some "SIGFPE"   | 9 -> Some "SIGKILL"  | 11 -> Some "SIGSEGV"
  | 13 -> Some "SIGPIPE" | 14 -> Some "SIGALRM" | 15 -> Some "SIGTERM"
  | 24 -> Some "SIGXCPU" | 25 -> Some "SIGXFSZ"
  | _ -> None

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
  | Static_runner_not_found file ->
      Location.errorf ~loc
        "Cannot find %a,@ the static-program runner built with the \
         compiler."
        Style.inline_code file
  | Static_link_failed msg ->
      Location.errorf ~loc
        "Linking this unit's compile-time part failed:@ %s" msg
  | Macro_object_not_found { file; unit_name } ->
      Location.errorf ~loc
        "Cannot find %a, which holds the compile-time definitions of %a."
        Style.inline_code file Style.inline_code unit_name
  | Static_program_failed { base; status } ->
      Location.errorf ~loc
        "Compile-time evaluation failed:@ the static program %s.@ \
         Its object %a,@ the compile-time object of the unit %a@ \
         and the object list %a@ were kept for inspection."
        (describe_status status)
        Style.inline_code (base ^ ".cmo")
        Style.inline_code (base ^ "-macros.cmo")
        Style.inline_code (base ^ ".objs")
  | Static_program_no_holes { base } ->
      Location.errorf ~loc
        "Compile-time evaluation ended before the code of the splices \
         was complete.\
       @ The static program exited with status 0 before writing it;\
       @ compile-time code calling %a would do this.\
       @ Its object %a,@ the compile-time object of the unit %a\
       @ and the object list %a\
       @ were kept for inspection."
        Style.inline_code "exit"
        Style.inline_code (base ^ ".cmo")
        Style.inline_code (base ^ "-macros.cmo")
        Style.inline_code (base ^ ".objs")
  | Static_program_reported msg ->
      Location.errorf ~loc "%s" msg

let () =
  Location.register_error_of_exn
    (function
      | Error (loc, err) -> Some (report_error loc err)
      | _ -> None)
