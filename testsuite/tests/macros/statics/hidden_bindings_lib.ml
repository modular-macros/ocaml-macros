(* Static bindings that the interface hides, which the generators that
   it shows use *)
$let secret = 41
$let[..] reveal () = Expr.int (secret + 1)
module Inner = struct
  $let also_secret = 7
  $let[..] shown () = Expr.int also_secret
end
