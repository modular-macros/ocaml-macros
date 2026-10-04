(* A member of the archive reached through its external only *)
let () = print_endline "Required_units_external initialized"
external compare_strings : string -> string -> int = "caml_string_compare"
