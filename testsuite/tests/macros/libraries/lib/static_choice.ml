(* A unit whose only compile-time code is a static binding that uses a
   unit generative at evaluation *)
$let witness () =
  match Choice.proof with Some Choice.Refl -> Choice.f Choice.v | None -> 0
