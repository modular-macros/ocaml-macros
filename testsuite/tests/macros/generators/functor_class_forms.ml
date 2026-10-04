(* TEST
 flags = "-w -a";
 {
   setup-ocamlc.byte-build-env;
   ocamlc.byte;
   run;
   check-program-output;
 }{
   setup-ocamlopt.byte-build-env;
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* A class or an object in the body of a functor that splices the code
   of a generator of that body belongs to its application of the
   functor, whatever the generator's code names in the body and
   wherever in the class the splice stands. *)

module F (X : sig val k : int end) = struct
  let y = X.k * 10
  $let[..] gen () = << X.k >>
  $let[..] gen_y () = << y >>
  let o = object method m = $(gen ()) end
  class with_value = object val v = $(gen ()) method m = v end
  class with_parameter (a : int) = object method m = a + $(gen ()) end
  class of_body = object method m = $(gen_y ()) end
  class both = object method m = $(gen ()) method n = X.k end
end

module A = F (struct let k = 1 end)
module B = F (struct let k = 2 end)

let () =
  Printf.printf "%d%d %d%d %d%d %d %d %d%d%d\n"
    A.o#m B.o#m
    (new A.with_value)#m (new B.with_value)#m
    (new A.with_parameter 0)#m (new B.with_parameter 0)#m
    (new A.of_body)#m (new B.of_body)#m
    (new A.both)#m (new B.both)#m (new B.both)#n
