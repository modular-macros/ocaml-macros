(* TEST *)

(* A method of a class in the body of a functor may splice code that
   names the functor's parameter. *)

module F (X : sig val k : int end) = struct
  class c = object method m = $(<< X.k + 1 >>) end
end

module N = F (struct let k = 41 end)

let () = print_int (new N.c)#m; print_newline ()
