val kept : int
val spliced : int
module Plain : sig val q : int end
module R : sig val u : int end
module F : functor (P : sig val d : int val k : int end) ->
  sig module L : sig module K : sig val k : int end end end
