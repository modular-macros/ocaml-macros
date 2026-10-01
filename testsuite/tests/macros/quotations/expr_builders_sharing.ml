(* TEST
 expect;
*)

(* The code of switches whose cases have equal bodies, which the
   builders give one occurrence.  Distinct bodies stay in line.  The
   keys of equal bodies, whether one value or equal values built apart,
   jump to one handler of a static exit; the handlers are in the order
   of the bodies' first occurrences, the first innermost, and a body of
   one key stays in line.  Bodies with binders built apart are not
   equal, since each build renames the binders.  A string whose body is
   that of the default falls through to it, as does an interval whose
   body is that of the failure action of CamlinternalLam; through
   Expr.switch_intervals the failure action is the exit to the default,
   which no body equals.  A repeated key is refused, whether or not its
   bodies are equal. *)

let distinct =
  Expr.string_switch << "b" >>
    [ ("c", << 3 >>); ("a", << 1 >>); ("b", << 2 >>) ] << 0 >>
;;
[%%expect{|
val distinct : int expr =
  <code (stringswitch "b" case "a": 1
                          case "b": 2
                          case "c": 3
                          default: 0)>
|}]

let interleaved =
  let two = << 2 >> in
  Expr.string_switch << "e" >>
    [ ("a", << 1 >>); ("b", two); ("c", << 1 >>); ("d", << 3 >>);
      ("e", two); ("f", << 1 >>) ]
    << 0 >>
;;
[%%expect{|
val interleaved : int expr =
  <code
    (catch
      (catch
        (stringswitch "e"
         case "a": (exit -1)
         case "b": (exit -2)
         case "c": (exit -1)
         case "d": 3
         case "e": (exit -2)
         case "f": (exit -1)
         default: 0)
       with (-1) 1)
     with (-2) 2)>
|}]

let binders =
  let shared = << let x = 1 in x >> in
  Expr.string_switch << "a" >>
    [ ("a", << let x = 1 in x >>); ("b", shared); ("c", << let x = 1 in x >>);
      ("d", shared) ]
    << 0 >>
;;
[%%expect{|
val binders : int expr =
  <code
    (catch
      (stringswitch "a"
       case "a": (let (x = 1) x)
       case "b": (exit -3)
       case "c": (let (x_1 = 1) x_1)
       case "d": (exit -3)
       default: 0)
     with (-3) (let (x_2 = 1) x_2))>
|}]

let defaulted =
  Expr.string_switch << "a" >>
    [ ("a", << 0 >>); ("b", << 1 >>); ("c", << 0 >>) ] << 0 >>
let all_defaulted =
  Expr.string_switch << "a" >> [ ("a", << 0 >>); ("b", << 0 >>) ] << 0 >>
;;
[%%expect{|
val defaulted : int expr = <code (stringswitch "a" case "b": 1
                                                   default: 0)>
val all_defaulted : int expr = <code (seq "a" 0)>
|}]

let intervals =
  Expr.switch_intervals (module Int) << 4 >> ~numconsts:10
    [ ([ (0, 1) ], << "low" >>); ([ (2, 2) ], << "two" >>);
      ([ (8, 9) ], << "high" >>); ([ (5, 6) ], << "low" >>);
      ([ (3, 3) ], << "other" >>) ]
    (Some << "other" >>)
;;
[%%expect{|
val intervals : string expr =
  <code
    (catch
      (let (i = 4)
        (if (&& (>= i 0) (< i 10))
          (catch
            (catch
              (switch i
               case int 0: (exit -5)
               case int 1: (exit -5)
               case int 2: "two"
               case int 3: "other"
               case int 5: (exit -5)
               case int 6: (exit -5)
               case int 8: (exit -6)
               case int 9: (exit -6)
               default: (exit -4))
             with (-5) "low")
           with (-6) "high")
          (exit -4)))
     with (-4) "other")>
|}]

let failing =
  let unquote : 'a. 'a expr -> CamlinternalLam.lam =
    fun e -> fst (Obj.magic e) in
  let other = << "other" >> in
  (Obj.magic
     (CamlinternalLam.switch_intervals (unquote << 4 >>) ~numconsts:10
        [ ([ (0, 1); (5, 6) ], unquote << "low" >>);
          ([ (3, 3) ], unquote << "other" >>);
          ([ (8, 9) ], unquote other);
          ([ (2, 2) ], unquote << "two" >>) ]
        (Some (unquote other)),
      CamlinternalQuote.Identifier.empty)
   : string expr)
;;
[%%expect{|
val failing : string expr =
  <code
    (catch
      (switch 4
       case int 0: (exit -7)
       case int 1: (exit -7)
       case int 2: "two"
       case int 5: (exit -7)
       case int 6: (exit -7)
       default: "other")
     with (-7) "low")>
|}]

let refused f = match f () with _ -> "built" | exception Invalid_argument m -> m
let repeated_string =
  refused (fun () ->
    Expr.string_switch << "a" >>
      [ ("a", << 1 >>); ("b", << 2 >>); ("a", << 1 >>) ] << 0 >>)
let repeated_integer =
  refused (fun () ->
    Expr.switch_intervals (module Int) << 1 >> ~numconsts:10
      [ ([ (0, 3) ], << 1 >>); ([ (5, 6) ], << 2 >>); ([ (3, 4) ], << 1 >>) ]
      None)
;;
[%%expect{|
val refused : (unit -> 'a) -> string = <fun>
val repeated_string : string = "Expr.string_switch: duplicate case"
val repeated_integer : string =
  "Expr.switch_intervals: overlapping intervals"
|}]
