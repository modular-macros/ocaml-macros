(* TEST
 toplevel;
*)

(* The toplevel catches a call of exit in compile-time code without
   registering a function with at_exit.  The blocks that Stdlib.at_exit
   allocates and that stay live are as many after phrases with a
   compile-time part as before, and one more phrase that calls at_exit
   itself shows that they are counted. *)

let allocated = ref 0 and released = ref 0;;
let observe a =
  match Printexc.backtrace_slots a.Gc.Memprof.callstack with
  | Some frames when Array.exists
      (fun s -> Printexc.Slot.name s = Some "Stdlib.at_exit") frames ->
      incr allocated; Some ()
  | _ -> None;;
let release () = incr released;;
let _profile = Gc.Memprof.start ~sampling_rate:1. ~callstack_size:3
  { Gc.Memprof.alloc_minor = observe; alloc_major = observe;
    promote = (fun () -> Some ()); dealloc_minor = release;
    dealloc_major = release };;
let live () = Gc.full_major (); Gc.full_major (); !allocated - !released;;
let before = live ();;
ignore $(Expr.int 1);;
$let s = 1;;
let t = $(try exit 1 with _ -> Expr.int 0);;
let unchanged_by_compile_time_parts = live () = before;;
let () = at_exit ignore;;
let more_after_at_exit = live () > before;;
let _ = Gc.Memprof.stop ();;

(* The functions registered with at_exit and Domain.at_exit before a
   phrase whose compile-time part calls exit, or during it, do not run
   then: they run once, when the session ends, in their usual order,
   those of Domain.at_exit first.  A second call of exit is caught as
   the first is. *)

let () = at_exit (fun () -> print_endline "at_exit, before");;
let () = Domain.at_exit (fun () -> print_endline "Domain.at_exit, before");;
$let a =
  at_exit (fun () -> print_endline "at_exit, during");
  try exit 1 with _ -> 0;;
$let b = (try exit 2 with _ -> 0) + exit 3;;
let c = $(exit 4);;
let () = at_exit (fun () -> print_endline "at_exit, after");;
