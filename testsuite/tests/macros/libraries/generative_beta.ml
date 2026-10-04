(* TEST
 subdirectories = "lib";
 {
   setup-ocamlc.byte-build-env;
   flags = "-I lib -I-static lib";
   all_modules = "lib/rep.ml lib/beta_path.ml lib/beta_struct.ml lib/beta_spliced.ml lib/beta_spliced_struct.ml";
   compile_only = "true";
   ocamlc.byte;
   flags = "-I lib -I-static lib -static-use lib/rep.cmo \
            -static-use lib/beta_path.cmo -static-use lib/beta_struct.cmo \
            -static-use lib/beta_spliced.cmo \
            -static-use lib/beta_spliced_struct.cmo";
   all_modules = "lib/rep.cmo lib/beta_path.cmo lib/beta_struct.cmo \
                  lib/beta_spliced.cmo lib/beta_spliced_struct.cmo \
                  generative_beta.ml";
   compile_only = "false";
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   flags = "-I lib -I-static lib";
   all_modules = "lib/rep.ml lib/beta_path.ml lib/beta_struct.ml lib/beta_spliced.ml lib/beta_spliced_struct.ml";
   compile_only = "true";
   ocamlc.byte;
   ocamlopt.byte;
   flags = "-I lib -I-static lib -static-use lib/rep.cmo \
            -static-use lib/beta_path.cmo -static-use lib/beta_struct.cmo \
            -static-use lib/beta_spliced.cmo \
            -static-use lib/beta_spliced_struct.cmo";
   all_modules = "lib/rep.cmx lib/beta_path.cmx lib/beta_struct.cmx \
                  lib/beta_spliced.cmx lib/beta_spliced_struct.cmx \
                  generative_beta.ml";
   compile_only = "false";
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* An unpack of a packed module expression at the top level of a
   structure, [(val (module M : S) : S)], is the module expression's own
   evaluation, [(M : S)], and chooses nothing of itself; an unpack of a
   splice chooses nothing when the code the splice builds denotes one
   module: a path of another unit or a structure (a module of the
   unit itself: generative_beta_local.ml).  The units are usable by
   compile-time code. *)

let line = $(Expr.string (String.concat " "
  [ Beta_path.show Beta_path.v;
    Beta_struct.show Beta_struct.v;
    Beta_spliced.show Beta_spliced.v;
    Beta_spliced_struct.show Beta_spliced_struct.v ]))
let () = print_endline line
