(* A generator whose code calls an external of a run-time unit *)
$let[..] compare () = << Quoted_external.compare_strings "a" "b" >>
