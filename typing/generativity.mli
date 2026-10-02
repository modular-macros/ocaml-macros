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

type unpack =
  | Choosing
  | Spliced
  | Unknown_functor

type t =
  { unpacks : unpack option;
    functors : string list;
    mentions : (string option * string) list;
 }

val none : t

type pending =
  { pend_loc : Location.t;
    pend_env : Env.t;
    pend_mty : Types.module_type }

val of_implementation : Typedtree.implementation -> t * pending list

val module_bindings : Typedtree.structure -> Types.module_type Ident.Map.t

val spliced : t -> t

type reason =
  | Unpacks of unpack
  | Applies of string

val generative : (string * t) list -> (string * reason) list

val describe : reason -> string list

val describe_through : string list -> string
