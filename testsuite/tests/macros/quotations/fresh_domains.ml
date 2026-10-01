(* TEST
 {
   bytecode;
 }{
   native;
 }
*)

(* The allocators of fresh identifiers and of static-exception labels
   give distinct values when several domains allocate at once.  The
   freshness of binders keeps quotations hygienic, and a label pairs
   exits with their handler, so terms built in different domains and
   combined must not share either.  The values stay negative, apart from
   the compiler's.  Four domains start together and allocate from one
   allocator; every value is compared with all the others. *)

let domains = 4
let allocations = 20_000

let allocate fresh =
  let ready = Atomic.make 0 in
  let worker () =
    Atomic.incr ready;
    while Atomic.get ready < domains do Domain.cpu_relax () done;
    Array.init allocations (fun _ -> fresh ())
  in
  let workers = List.init domains (fun _ -> Domain.spawn worker) in
  Array.concat (List.map Domain.join workers)

let check what fresh stamp =
  let values = allocate fresh in
  let stamps = Array.map stamp values in
  Array.sort compare stamps;
  let repeated = ref 0 in
  for i = 1 to Array.length stamps - 1 do
    if stamps.(i) = stamps.(i - 1) then incr repeated
  done;
  if !repeated = 0 && stamps.(Array.length stamps - 1) < 0 then
    Printf.printf "%s: %d allocated, all distinct and negative\n"
      what (Array.length values)
  else
    Printf.printf "%s: %d allocated, %d repeated, greatest %d\n"
      what (Array.length values) !repeated
      stamps.(Array.length stamps - 1)

(* An identifier of the quotations' scopes is a term's identifier; all
   the fresh ones have the same name, so only their stamps differ. *)
let stamp (id : CamlinternalQuote.Identifier.t) =
  match (Obj.magic id : CamlinternalLam.Ident.t) with
  | Local { name = "x"; stamp } -> stamp
  | _ -> failwith "not a local identifier named x"

let () =
  check "identifiers" (fun () -> CamlinternalQuote.Identifier.fresh "x")
    stamp;
  check "static exits" CamlinternalLam.fresh_exit Fun.id
