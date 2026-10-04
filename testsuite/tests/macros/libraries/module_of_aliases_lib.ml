module G = struct
  $let[..] n (x : int expr) = << 1 + $(x) >>
  $let k = 7
end

module T $(P : sig end) = struct let w = 3 end

module Outer = struct
  module K = struct $let c = 5  let r = 1 end
end
