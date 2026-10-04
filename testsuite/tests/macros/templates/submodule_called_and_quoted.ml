(* TEST *)

(* A splice in the body of a template uses a module of the body at both
   levels: it calls a generator of the module and quotes a value of it.
   The quoted reference is to the run-time part of the module. *)

module L $(P : sig val p : int end) = struct
  module M = struct
    $let[..] w (y : int expr) = << $y + 1 >>
    let b = 1
  end
  let a = $(M.w << M.b >>)
  let c = $(ignore (M.w << 0 >>); << M.b >>)

  (* The generator is not the first compile-time component, reads a
     value of its own module, and lies one module further in. *)
  module N = struct
    $let k = 5
    module O = struct
      let d = 10
      $let[..] v (y : int expr) = << $y + d + $(Expr.int k) >>
    end
    let e = 100
  end
  let f = $(N.O.v << N.e + N.O.d + P.p >>)
  let g = fun x -> $(N.O.v << x + M.b >>) + $(M.w << N.e >>)
end

module E = struct let p = 1000 end
module R = L$(E)
module R' = L$(struct let p = 2000 end)

let () =
  Printf.printf "%d %d %d %d %d\n" R.a R.c R.f (R.g 7) R'.f
