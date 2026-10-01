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

module Ident : sig
    module Unscoped : sig
      type desc = { name: string; stamp: int }
      type state =
        | Udesc of desc
        | Ulink of t
      and t = { mutable state : state }

      val get_desc : t -> desc
    end

    type t =
        Local of { name: string; stamp: int }
      | Scoped of { name: string; stamp: int; scope: int }
      | Global of string
      | Predef of { name: string; stamp: int }
      | Unscoped of Unscoped.t

    val compare : t -> t -> int
end

type lam

val const : 'a -> lam

val var : Ident.t -> lam

val make_iarray : lam list -> lam

val letrec : (Ident.t * lam) list -> lam -> lam

val is_function : lam -> bool

val fresh_exit : unit -> int

val reset_exit_count : unit -> unit

val exit_to : int -> lam

val catch : lam -> int -> lam -> lam

val switch : lam -> numconsts:int -> (int * lam) list -> lam option -> lam

val switch_intervals :
  lam -> numconsts:int -> ((int * int) list * lam) list -> lam option -> lam

val string_switch : lam -> (string * lam) list -> lam -> lam
