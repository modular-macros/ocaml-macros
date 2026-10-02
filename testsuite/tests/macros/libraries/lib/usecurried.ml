module Arg = struct
  module type T = sig type t end
  let m = (module struct type t = int end : T)
end
module R = Curried.Mk (Arg) ()
let size = 1
