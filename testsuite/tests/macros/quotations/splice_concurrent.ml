(* TEST
 readonly_files = "splice_concurrent_peer.ml";
 {
   setup-ocamlc.byte-build-env;
   module = "splice_concurrent_peer.ml";
   ocamlc.byte;
   module = "";
   set SPLICE_PEER = "${ocamlrun} ${ocamlc_byte} -nostdlib -I ${ocamlsrcdir}/stdlib -c splice_concurrent.ml";
   flags = "-static-use splice_concurrent_peer.cmo";
   ocamlc.byte;
   run;
   check-program-output;
 }{
   native-compiler;
   setup-ocamlc.byte-build-env;
   module = "splice_concurrent_peer.ml";
   ocamlc.byte;
   module = "";
   set SPLICE_PEER = "${ocamlrun} ${ocamlopt_byte} -nostdlib -I ${ocamlsrcdir}/stdlib -c splice_concurrent.ml";
   flags = "-static-use splice_concurrent_peer.cmo";
   ocamlc.byte;
   run;
   check-program-output;
 }{
   native-compiler;
   setup-ocamlopt.byte-build-env;
   module = "splice_concurrent_peer.ml";
   ocamlc.byte;
   module = "";
   set SPLICE_PEER = "${ocamlrun} ${ocamlc_byte} -nostdlib -I ${ocamlsrcdir}/stdlib -c splice_concurrent.ml";
   flags = "-static-use splice_concurrent_peer.cmo";
   ocamlopt.byte;
   run;
   check-program-output;
 }
*)

(* Two compilations of one unit in one directory at once, as a build
   system runs ocamlc and ocamlopt, share none of the files of the runs
   of their static programs.  The runner of this compilation runs the
   other one to its end before it loads its own static program (see
   splice_concurrent_peer.ml), and both succeed, by either compiler. *)

let n = $(Expr.int 42)
let () = print_int n; print_newline ()
