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

val const : 'a -> Lambda.lambda

val quote_expression : Lambda.lambda -> Lambda.lambda

val closed : Lambda.lambda -> Lambda.lambda

val quote_access : Ident.t Ident.Map.t -> Lambda.lambda -> Lambda.lambda

val transl_close_function :
  Location.t -> Ident.Set.t -> (Ident.t Ident.Map.t -> Lambda.lambda) ->
  Ident.t list * Ident.t list * Lambda.lambda
val close_quoted : Ident.t Ident.Map.t -> Lambda.lambda -> Lambda.lambda
val transl_close_quotation : Location.t -> Ident.Set.t -> Lambda.lambda -> Lambda.lambda

val remove_events : Lambda.lambda -> Lambda.lambda

val quote_module_holes : Lambda.lambda -> Lambda.lambda

val fill_holes : Lambda.lambda -> Lambda.lambda array -> Lambda.lambda

val number_holes : Lambda.lambda -> Lambda.lambda

val hole_locations : Lambda.lambda -> Lambda.scoped_location array

val module_builder : Lambda.lambda -> Lambda.lambda
