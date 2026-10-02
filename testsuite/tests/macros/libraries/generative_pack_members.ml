(* TEST
 subdirectories = "lib";
 setup-ocamlc.byte-build-env;
 compile_only = "true";
 flags = "-I lib -for-pack Pk";
 all_modules = "lib/pk_intf.mli lib/pm1.ml lib/pk_apply.ml";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/rep.cmo -for-pack Pks";
 all_modules = "lib/rep.ml lib/pks_spliced.ml";
 ocamlc.byte;
 flags = "-I lib -for-pack Pkc";
 all_modules = "lib/pkc_choosing.ml";
 ocamlc.byte;
 compile_only = "false";
 flags = "-pack";
 all_modules = "lib/pk_intf.cmi lib/pm1.cmo lib/pk_apply.cmo";
 program = "lib/pk.cmo";
 ocamlc.byte;
 all_modules = "lib/pks_spliced.cmo";
 program = "lib/pks.cmo";
 ocamlc.byte;
 all_modules = "lib/pkc_choosing.cmo";
 program = "lib/pkc.cmo";
 ocamlc.byte;
 compile_only = "true";
 flags = "-I lib";
 all_modules = "lib/pk_client.ml";
 ocamlc.byte;
 ocamlc_byte_exit_status = "2";
 flags = "-I lib -I-static lib -static-use lib/pk.cmo";
 flags += " -static-use lib/pk_client.cmo";
 all_modules = "lib/pk_use_client.ml";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/rep.cmo";
 flags += " -static-use lib/pks.cmo";
 all_modules = "lib/pk_use_spliced.ml";
 ocamlc.byte;
 flags = "-I lib -I-static lib -static-use lib/rep.cmo";
 flags += " -static-use lib/pkc.cmo";
 all_modules = "lib/pk_use_choosing.ml";
 ocamlc.byte;
 check-ocamlc.byte-output;
 ocamlc_byte_exit_status = "0";
 compile_only = "false";
 flags = "-I lib -I-static lib -static-use lib/pk.cmo";
 all_modules = "generative_pack_members.ml";
 program = "${test_build_directory}/generative_pack_members.byte";
 ocamlc.byte;
 run;
 check-program-output;
*)

(* A packed unit is generative at evaluation as its members are, and a
   functor of a member is named by its path in the packed unit: a unit
   that applies the functor G of the member Pk_apply, whose body applies
   a functor of another member that unpacks a first-class module, is
   refused; a pack with a member that may choose, or that chooses, is
   refused.  A pack whose members only apply functors of other units, or
   have no implementation, is not, and is usable by compile-time code. *)

let n = $(Expr.int Pk.Pk_apply.size)
let () = print_int n; print_newline ()
