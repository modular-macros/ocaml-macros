module M : sig module D : sig val y : int end $val g : int end

module N : sig
  module Inner : sig module D : sig val y : int end $val h : int end
end

module A : sig
  $val k : int
  module Mark : sig val get : unit -> int val set : unit -> unit end
end

module Al : sig
  module Mark : sig val get : unit -> int end
  module Whole : sig $val k : int module Mark : sig val get : unit -> int end end
  $val j : int
end

module Across : sig val x : int end
