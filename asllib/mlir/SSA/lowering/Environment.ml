module Names = Map.Make (String)

type t = {
  next_source_identity : int ref;
  mutable bindings : Representation.AST.source_identity Names.t;
}

(* Executable computations share this allocator. Judgement terms allocate locally. *)
let create () = {
  next_source_identity = ref 0;
  bindings = Names.empty;
}

(* Branches start with the same bindings but share the identity allocator. *)
let fork env = {
  next_source_identity = env.next_source_identity;
  bindings = env.bindings;
}

let fresh_source_identity env =
  let result = !(env.next_source_identity) in
  incr env.next_source_identity;
  Representation.AST.SourceIdentity result

let bind env name result =
  env.bindings <- Names.add name result env.bindings

let lookup env name =
  match Names.find_opt name env.bindings with
  | Some result -> Ok result
  | None -> Error (Common.Unknown_reference name)
