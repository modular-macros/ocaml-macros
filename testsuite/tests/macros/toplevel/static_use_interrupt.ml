(* TEST
 hasunix;
 shared-libraries;
 ld_library_path += "${ocamlsrcdir}/otherlibs/unix";
 flags = "-I ${ocamlsrcdir}/otherlibs/unix";
 flags += " -I-static ${ocamlsrcdir}/otherlibs/unix";
 toplevel;
*)

(* An archive with C stubs can be loaded for compile-time code.  An
   interrupt during the evaluation of compile-time code interrupts the
   phrase, which leaves nothing behind, and the session goes on. *)

#static_use "unix.cma";;
$let before = 1;;
$let before = 2
 $let () =
   Unix.kill (Unix.getpid ()) Sys.sigint;
   for _ = 1 to 10_000_000 do ignore (Sys.opaque_identity ()) done;;
let a = $(Expr.int before);;
