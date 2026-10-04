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

val to_cmo :
  source_file:string ->
  prefix:string ->
  required_globals:Ident.Set.t ->
  Lambda.lambda ->
  unit

val to_channel :
  out_channel ->
  source_file:string ->
  prefix:string ->
  required_globals:Ident.Set.t ->
  Lambda.lambda ->
  unit
