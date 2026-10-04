(* A template applied in the structure given to a functor; neither the
   template's result nor the functor has compile-time components. *)
module T $(P : sig end) = struct let x = 1 end
module E = struct end
module F (A : sig module R : sig val x : int end end) = struct
  let y = A.R.x + 1
end
module X = F (struct module R = T$(E) end)
$let k = 40
