(* TEST
 ocamlc_byte_exit_status = "2";
 setup-ocamlc.byte-build-env;
 ocamlc.byte;
*)

(* An equation of a quoted match holds in the quotations of a splice of
   its arm, and not in the splice: a type of the splice that a named
   type variable shares with such a quotation is not refined by the
   equation, and the program is refused. *)

type (_, _) eql = Refl : ('a, 'a) eql
type 'x l = 'x list
let cast : type a. (a, int) eql expr -> a list -> int list = fun r x ->
  let res : int list ref = ref [] in
  let _ = << match $r with Refl ->
     $( let module M = struct
          let y : 'x =
            let y : 'x = Fun.id x in
            ignore (<< ([0] : 'x) >> : int l expr);
            y
        end in
        res := M.y; << () >> ) >> in
  !res
let () =
  match cast << assert false >> ["hello"] with
  | n :: _ -> print_int n; print_newline ()
  | [] -> ()
