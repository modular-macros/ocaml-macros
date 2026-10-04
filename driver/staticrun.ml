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

module _ (X : sig
    type failure =
      { loc : Location.t;
        message : string;
        application : Location.t option }
    val run :
      Location.t -> string -> Location.t option -> (unit -> Obj.t) -> Obj.t
  end) : module type of Static_report = X
module _ (X : sig val write : Obj.t -> unit end)
  : module type of Static_holes = X

let unit_of_object file =
  String.capitalize_ascii Filename.(remove_extension (basename file))

let report link_file msg =
  Out_channel.with_open_bin link_file
    (fun oc -> output_value oc (msg : string));
  exit 3

let () =
  match Sys.argv with
  | [| _; objs_file; link_file; failure_file; holes_file |] ->
      Static_replies.failure_file := failure_file;
      Static_replies.holes_file := holes_file;
      let objects =
        try
          In_channel.with_open_bin objs_file
            (fun ic -> (input_value ic : string list))
        with Sys_error msg -> report link_file msg
      in
      Dynlink.allow_unsafe_modules true;
      let rec load = function
        | [] -> ()
        | f :: rest ->
            begin try Dynlink.loadfile f with
            | Dynlink.Error (Dynlink.Unavailable_unit g)
            | Dynlink.Error
                (Dynlink.Linking_error (_, Dynlink.Undefined_global g)) ->
                report link_file
                  (Printf.sprintf "%s referenced from %s" g
                     (unit_of_object f))
            | Dynlink.Error (Dynlink.Library's_module_initializers_failed exn)
              when List.compare_length_with rest 1 = 0 ->
                ignore
                  (Static_report.run Location.none
                     "the compile-time part of this unit" None
                     (fun () -> raise exn))
            | Dynlink.Error e -> report link_file (Dynlink.error_message e)
            | Sys_error msg -> report link_file msg
            end;
            load rest
      in
      load objects
  | _ ->
      prerr_endline
        "usage: staticrun <objects-file> <link-error-file> <failure-file> \
         <holes-file>";
      exit 4
