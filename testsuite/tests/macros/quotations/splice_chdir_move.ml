(* Given to -static-use by splice_chdir.ml: the runner loads it before
   the compile-time part of Splice_chdir_lib, and its initialisation
   moves to a new directory.  This file is not a test. *)

let move () =
  if not (Sys.file_exists "moved") then Sys.mkdir "moved" 0o755;
  Sys.chdir "moved"

let () = move ()
