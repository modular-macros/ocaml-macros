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
  generativity:(Generativity.t * Generativity.pending list) ->
  fallback:(generativity:Generativity.t -> unit) ->
  finish:(generativity:Generativity.t -> Lambda.program -> unit) ->
  unit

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
