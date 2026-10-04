val kept : int
$val s : int
val spliced : int
module Mixed : sig val b : int $val m : int end
module Plain : sig val q : int end
module F : functor (P : sig val d : int val k : int end) ->
  sig module L : sig module K : sig val k : int end end end
module G : functor (P : sig end) ->
  functor $(Q : sig val d : int val k : int end) ->
  sig val w : int val r : int end
module T : $(X : sig val u : int val v : int end) ->
  sig $val t : int val w : int end
module R : sig val u : int end
