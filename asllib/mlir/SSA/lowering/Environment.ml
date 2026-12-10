module Names = Map.Make (String)

type t = {
  mutable next_identity : Representation.AST.identity;
  mutable bindings : Representation.AST.identity Names.t;
}

(* Share the allocator with nested computations and annotation bounds. *)
let create () = { next_identity = 0; bindings = Names.empty }

let fresh_identity env =
  let result = env.next_identity in
  env.next_identity <- result + 1;
  result

let bind env name result =
  env.bindings <- Names.add name result env.bindings

let lookup env name =
  match Names.find_opt name env.bindings with
  | Some result -> Ok result
  | None -> Error (Common.Unknown_reference name)
