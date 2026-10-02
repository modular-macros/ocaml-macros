module type S = sig type t end
let p = (module struct type t = int end : S)
module F () = struct include (val p : S) end
module Sub = struct module F = F end
