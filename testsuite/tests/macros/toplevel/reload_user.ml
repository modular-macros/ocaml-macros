(* Helper unit for reload.ml, whose compile-time part requires that of
   Reload_lib, and whose run-time part does not require Reload_lib *)

$let tens = 10 * Reload_lib.n
$let () = print_endline "compile-time part of Reload_user"
