(* TEST
 readonly_files = "translation_warnings_lib.ml";
 {
   setup-ocamlc.byte-build-env;
   all_modules = "translation_warnings_lib.ml translation_warnings.ml";
   compile_only = "true";
   ocamlc.byte;
   check-ocamlc.byte-output;
 }{
   setup-ocamlopt.byte-build-env;
   all_modules = "translation_warnings_lib.ml translation_warnings.ml";
   compile_only = "true";
   ocamlopt.byte;
   check-ocamlopt.byte-output;
 }
*)

(* A template's body is translated by each part of the unit: the
   run-time part for the roots of the template's environment, the
   compile-time part for its component function, which builds the
   fragment and the record.  A warning of the translation of the body is
   reported once, by the compile-time part: with no application of the
   template, with one and with several, for the code of a splice, of a
   static binding and of a generator in the body, and for a template
   defined in a functor body or in another template's body.  The unit
   has a static program; [Translation_warnings_lib] has none. *)

module F0 $() = struct
  let f y = y + 1 [@@inline] [@@inline]
end

module F1 $() = struct
  let f y = y + 2 [@@inline] [@@inline]
end
module A1 = F1$()

module F2 $() = struct
  let f y = y + 3 [@@inline] [@@inline]
end
module A2 = F2$()
module B2 = F2$()

module Fs $() = struct
  let n = $(let g y = y + 4 [@@inline] [@@inline] in ignore (g 0); << 4 >>)
  $let s = let g y = y + 5 [@@inline] [@@inline] in g 0
  $let[..] m () = let g y = y + 6 [@@inline] [@@inline] in Expr.int (g s)
  let p = $(m ())
end
module As = Fs$()
module Bs = Fs$()

module G () = struct
  module F $() = struct
    let f y = y + 7 [@@inline] [@@inline]
  end
  module A = F$()
end
module AG = G ()

module T $() = struct
  module F $() = struct
    let f y = y + 8 [@@inline] [@@inline]
  end
  module A = F$()
end
module AT = T$()
module BT = T$()
