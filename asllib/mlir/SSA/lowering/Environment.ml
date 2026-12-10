module Names = Map.Make (String)

type t = {
  mutable next_reference : Representation.AST.reference;
  mutable bindings : Representation.AST.reference Names.t;
}

(* Share the allocator with nested computations and annotation bounds. *)
let create () = { next_reference = 0; bindings = Names.empty }

let fresh_reference env =
  let result = env.next_reference in
  env.next_reference <- result + 1;
  result

let bind env name result =
  env.bindings <- Names.add name result env.bindings

let lookup env name =
  match Names.find_opt name env.bindings with
  | Some result -> Ok result
  | None -> Error (Common.Unknown_reference name)
