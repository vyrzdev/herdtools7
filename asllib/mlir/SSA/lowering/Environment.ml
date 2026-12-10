module Names = Map.Make (String)

type t = {
  mutable next_source_identity : int;
  mutable bindings : Representation.AST.source_identity Names.t;
}

(* Executable computations share this allocator. Judgement terms allocate locally. *)
let create () = { next_source_identity = 0; bindings = Names.empty }

let fresh_source_identity env =
  let result = env.next_source_identity in
  env.next_source_identity <- result + 1;
  Representation.AST.SourceIdentity result

let bind env name result =
  env.bindings <- Names.add name result env.bindings

let lookup env name =
  match Names.find_opt name env.bindings with
  | Some result -> Ok result
  | None -> Error (Common.Unknown_reference name)
