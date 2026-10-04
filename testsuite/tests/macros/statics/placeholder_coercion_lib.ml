module M = struct
  module D = struct let x = 1 let y = 2 end
  $let g = 3
end

module N = struct
  module Inner = struct
    module D = struct let x = 4 let y = 5 end
    $let h = 6
  end
end

module A = struct
  $let k = 7
  module Mark = struct let get () = 8 let set () = () end
end

module Al = struct
  module Mark = A.Mark
  module Whole = A
  $let j = 9
end

module Across = Placeholder_coercion_other
