(* An unpack inside an expression of compile-time code binds a module
   that nothing outside the expression can name, and that quoted code
   cannot name. *)
module type S = sig type t val v : t val show : t -> string end
$let choose () : (module S) =
  if Sys.getenv_opt "CHOICE" <> None
  then (module struct type t = int let v = 1 let show = string_of_int end)
  else (module struct type t = string let v = "s" let show x = x end)
$let n = let module M = (val choose ()) in String.length (M.show M.v)
$let[..] width () = Expr.int n
