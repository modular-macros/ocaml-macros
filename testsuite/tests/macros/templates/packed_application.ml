(* TEST
 expect;
*)

(* A template cannot be applied in a module that an expression packs:
   as the module itself or in a structure, at the top level, in the
   body of a functor or in the body of a template. *)

module type S = sig end
module G $(Y : S) = struct end
module V = struct end
;;
[%%expect{|
module type S = sig end
module G : $(Y : S) -> sig end
module V : sig end
|}]

let m = (module G$(V) : S)
;;
[%%expect{|
Line 1, characters 16-21:
1 | let m = (module G$(V) : S)
                    ^^^^^
Error: A template cannot be applied inside an expression.
       Apply it at the top level of a structure ("module M = F$(V)")
       and refer to that module here.
|}]

let m = (module struct module A = G$(V) end : S)
;;
[%%expect{|
Line 1, characters 34-39:
1 | let m = (module struct module A = G$(V) end : S)
                                      ^^^^^
Error: A template cannot be applied inside an expression.
       Apply it at the top level of a structure ("module M = F$(V)")
       and refer to that module here.
|}]

let m = (module struct include G$(struct end) end : S)
;;
[%%expect{|
Line 1, characters 31-45:
1 | let m = (module struct include G$(struct end) end : S)
                                   ^^^^^^^^^^^^^^
Error: A template cannot be applied inside an expression.
       Apply it at the top level of a structure ("module M = F$(V)")
       and refer to that module here.
|}]

module F (X : S) = struct
  let m = (module struct module A = G$(V) end : S)
end
;;
[%%expect{|
Line 2, characters 36-41:
2 |   let m = (module struct module A = G$(V) end : S)
                                        ^^^^^
Error: A template cannot be applied inside an expression.
       Apply it at the top level of a structure ("module M = F$(V)")
       and refer to that module here.
|}]

module T $(X : S) = struct
  let m = (module struct module A = G$(V) end : S)
end
;;
[%%expect{|
Line 2, characters 36-41:
2 |   let m = (module struct module A = G$(V) end : S)
                                        ^^^^^
Error: A template cannot be applied inside an expression.
       Apply it at the top level of a structure ("module M = F$(V)")
       and refer to that module here.
|}]

module T $(X : S) = struct
  module H (Z : S) = struct
    let m = (module struct module A = G$(X) end : S)
  end
end
;;
[%%expect{|
Line 3, characters 38-43:
3 |     let m = (module struct module A = G$(X) end : S)
                                          ^^^^^
Error: A template cannot be applied inside an expression.
       Apply it at the top level of a structure ("module M = F$(V)")
       and refer to that module here.
|}]

(* The application bound in the structure is packed by its name. *)
module A = G$(V)
let m = (module A : S)
;;
[%%expect{|
module A : sig end
val m : (module S) = <module>
|}]
