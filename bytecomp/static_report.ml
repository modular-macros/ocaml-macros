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

type failure = Location.t * string

let message what = function
  | Effect.Unhandled (CamlinternalQuote.Identifier.FreeVar fvs)
  | CamlinternalQuote.Identifier.Escape fvs ->
      let names = CamlinternalQuote.Identifier.names fvs in
      Printf.sprintf
        "The code built by %s has %s escaping a quotation's scope: %s."
        what
        (match names with [_] -> "a variable" | _ -> "variables")
        (String.concat ", " names)
  | exn ->
      Printf.sprintf "Compile-time evaluation of %s raised %s."
        what (Printexc.to_string exn)

let run loc what f =
  try f () with
  | exn ->
      let failure = loc, message what exn in
      let oc = open_out_bin !Static_replies.failure_file in
      Fun.protect ~finally:(fun () -> close_out oc)
        (fun () -> Marshal.to_channel oc (failure : failure) []);
      exit 2
