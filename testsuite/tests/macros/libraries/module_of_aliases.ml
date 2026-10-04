(* TEST
 readonly_files = "module_of_aliases_lib.ml module_of_aliases_names.ml \
   module_of_aliases_copies.ml";
 {
   setup-ocamlc.byte-build-env;
   all_modules = "module_of_aliases_lib.ml module_of_aliases_names.ml \
     module_of_aliases_copies.ml module_of_aliases.ml";
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   all_modules = "module_of_aliases_lib.ml module_of_aliases_names.ml \
     module_of_aliases_copies.ml module_of_aliases.ml";
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* A module that holds only aliases of modules with compile-time
   components has no compile-time block of its own, and a unit of such
   modules no compile-time object.  Another unit names such a module,
   coerces it to a signature that shows what the aliases name, includes
   and opens it, and passes it to a template: the components are those
   of the modules that the aliases name.  A module that includes another
   stores what it includes, and its unit has an object, from which the
   components are read. *)

module Lib = Module_of_aliases_lib
module Names = Module_of_aliases_names

module M = (Names.A : sig module J : module type of Lib.G end)

module N =
  (Names.B : sig
     val z : int
     module In : sig module J : sig $val k : int end end
   end)

module U = (Names : sig module A : sig module J : sig $val k : int end end end)

module T $(P : sig module J : sig $val k : int end end) = struct
  let v = $(Expr.int P.J.k)
end
module I = T$(Names.A)

module Included = struct include Names.A end
module Opened = struct open Names.A  $let e = J.k + 1 end

module Wrapped =
  (struct module W = Names.A  $let h = << 2 >> end
   : sig $val h : int expr  module W : sig end end)

module E = struct end
module X = Names.F(E)
module Y = X.L$(E)

module Copies = Module_of_aliases_copies

let () =
  Printf.printf "%d %d %d %d %d %d %d %d %d\n"
    $(M.J.n << 40 >>) (N.z + $(Expr.int N.In.J.k)) $(Expr.int U.A.J.k) I.v
    $(Expr.int Included.J.k) $(Expr.int Opened.e) $(Wrapped.h) Y.w
    ($(Expr.int Copies.C.K.c) + Copies.C.K.r)
