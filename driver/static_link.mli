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

val build_static_program :
  native:bool -> Compile_common.info -> Typedtree.implementation ->
  Lambda.program

val implementation :
  native:bool ->
  Compile_common.info ->
  Typedtree.implementation ->
  fallback:(unit -> unit) ->
  finish:(Lambda.program -> unit) ->
  unit

type error =
  | Static_runner_not_found of string
  | Static_link_failed of string
  | Static_program_failed of { base : string; status : int }
  | Static_program_no_holes of { base : string }
  | Static_program_reported of string

exception Error of Location.t * error
