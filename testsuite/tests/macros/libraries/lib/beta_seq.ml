(* The code the splice builds names a module path after a recursive
   binding and a sequence: no choice. *)
include (val $(<< let rec count n = if n > 0 then count (n - 1) in
                  count 2;
                  (module Rep.Emulated : Rep.S) >>)
           : Rep.S)
