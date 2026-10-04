(* TEST
 flags = "-w -a";
 {
   bytecode;
 }{
   native;
 }
*)

(* Code that one splice of a template's body stores, spliced by another
   that quotes the variables that the code names: the second splice is
   closed over them, wherever the body binds them. *)

$let r : int expr option ref = ref None
$let s : (int -> int) expr option ref = ref None

module T $(X : sig val v : int end) = struct
  (* The parameter *)
  let a = $(r := Some << X.v + 1 >>; << 0 >>)
  let b = $(ignore << X.v >>; Option.get !r)

  (* A value of the body *)
  let k = 10
  let c = $(r := Some << k + 2 >>; << 0 >>)
  let d = $(ignore << k >>; Option.get !r)

  (* The parameter of a functor of the body *)
  module F (Y : sig val w : int end) = struct
    let e = $(r := Some << Y.w + X.v >>; << 0 >>)
    let f = $(ignore << Y.w + X.v >>; Option.get !r)
  end
  module FA = F (struct let w = 100 end)

  (* A value of a recursive definition, under functions *)
  let rec g = fun () -> $(s := Some << h >>; << 1 >>)
  and h = fun n ->
    if n = 0 then 7 else $(ignore << h >>; << $(Option.get !s) (n - 1) >>)

  (* The parameter of a template of the body, and what it captures *)
  module U $(Z : sig val u : int end) = struct
    let p = $(r := Some << Z.u + X.v + k >>; << 0 >>)
    let q = $(ignore << Z.u + X.v + k >>; Option.get !r)
  end
  module UA = U$(struct let u = 1000 end)
end

module M = T$(struct let v = 1 end)

let () = Printf.printf "%d %d %d %d %d\n" M.b M.d M.FA.f (M.h 3) M.UA.q
