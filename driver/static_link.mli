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

type macros_object

val with_macros_object :
  Compile_common.info -> (macros_object -> 'a) -> 'a

val implementation :
  native:bool ->
  macros_object ->
  Compile_common.info ->
  Typedtree.implementation ->
  fallback:(unit -> unit) ->
  finish:(Lambda.program -> unit) ->
  unit

type error =
  | Not_a_bytecode_object of string
  | Static_runner_not_found of string
  | Static_link_failed of string
  | Macro_object_not_found of { file : string; unit_name : string }
  | Static_program_failed of { base : string; status : int }
  | Static_program_no_holes of { base : string }
  | Static_program_reported of string

exception Error of Location.t * error
