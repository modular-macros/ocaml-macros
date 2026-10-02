(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 2002 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

open Misc
open Compile_common

let tool_name = "ocamlc"

let with_info =
  Compile_common.with_info ~native:false ~tool_name

let interface ~source_file ~output_prefix =
  let unit_info = Unit_info.make ~source_file Intf output_prefix in
  with_info ~dump_ext:"cmi" unit_info @@ fun info ->
  Compile_common.interface info

(** Bytecode compilation backend for .ml files. *)

let lambda_to_bytecode i { Lambda.code = lambda; required_globals; _ } =
  lambda
  |> print_if i.ppf_dump Clflags.dump_rawlambda Printlambda.lambda
  |> Simplif.simplify_lambda
  |> print_if i.ppf_dump Clflags.dump_lambda Printlambda.lambda
  |> Bytegen.compile_implementation (Unit_info.modname i.target)
  |> print_if i.ppf_dump Clflags.dump_instr Printinstr.instrlist
  |> fun bytecode -> bytecode, required_globals

let to_bytecode i Typedtree.{structure; coercion; _} =
  (structure, coercion)
  |> Profile.(record transl)
    (Translmod.transl_implementation (Unit_info.modname i.target))
  |> Profile.(record ~accumulate:true generate) (lambda_to_bytecode i)

let emit_bytecode i ~generativity (bytecode, required_globals) =
  let cmo = Unit_info.cmo i.target in
  let oc = open_out_bin (Unit_info.Artifact.filename cmo) in
  Misc.try_finally
    ~always:(fun () -> close_out oc)
    ~exceptionally:(fun () ->
       Misc.remove_file (Unit_info.Artifact.filename cmo)
    )
    (fun () ->
       bytecode
       |> Profile.(record ~accumulate:true generate)
         (Emitcode.to_file oc cmo ~required_globals ~generativity);
    )

let implementation ~start_from ~source_file ~output_prefix =
  let backend macros_object info typed =
    let generativity = Generativity.of_implementation typed in
    Static_link.implementation ~native:false macros_object info typed
      ~generativity
      ~fallback:(fun ~generativity ->
        emit_bytecode info ~generativity (to_bytecode info typed))
      ~finish:(fun ~generativity program ->
        emit_bytecode info ~generativity
          (Profile.(record ~accumulate:true generate)
             (lambda_to_bytecode info) program))
  in
  let unit_info = Unit_info.make ~source_file Impl output_prefix in
  with_info ~dump_ext:"cmo" unit_info @@ fun info ->
  match (start_from : Clflags.Compiler_pass.t) with
  | Parsing ->
      Static_link.with_macros_object info @@ fun macros_object ->
      Compile_common.implementation info ~backend:(backend macros_object)
  | _ -> Misc.fatal_errorf "Cannot start from %s"
           (Clflags.Compiler_pass.to_string start_from)
