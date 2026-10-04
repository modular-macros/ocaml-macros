(* A member of a compile-time library whose external a splice calls *)
let () = print_endline "Splice_external initialized"
external compare_strings : string -> string -> int = "caml_string_compare"
