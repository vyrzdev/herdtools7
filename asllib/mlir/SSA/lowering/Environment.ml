module Target = Representation.AST
module Names = Map.Make (String)

type binding = Binding : {
    reference : 'kind Target.reference;
    mutable_ : bool;
  } -> binding

type t = binding Names.t

let (let*) = Result.bind
let empty = Names.empty
let bindings = Names.bindings
let mem = Names.mem

let lookup name env =
  match Names.find_opt name env with
  | Some binding -> Ok binding
  | None -> Error (Common.Violation ("unbound local " ^ name))

let find : type k.
    k Target.kind -> string -> t -> (k Target.reference, Common.error) result =
 fun kind name env ->
  match lookup name env with
  | Error error -> Error error
  | Ok (Binding { reference; _ }) -> (
      match kind, reference.Target.kind with
      | Target.Integer, Target.Integer -> Ok reference
      | Target.Boolean, Target.Boolean -> Ok reference
      | _ -> Error (Common.Violation ("kind mismatch for local " ^ name)))

let declare ~mutable_ name reference env =
  (* ASL forbids declaring a name already in scope. Branch scopes are restored
     by exporting only bindings that existed before the branch. *)
  if Names.mem name env then
    Error (Common.Violation ("local already in scope: " ^ name))
  else Ok (Names.add name (Binding { reference; mutable_ }) env)

let replace name reference env =
  let* Binding { mutable_; _ } = lookup name env in
  let* _ = find reference.Target.kind name env in
  Ok (Names.add name (Binding { reference; mutable_ }) env)

let assign name reference env =
  let* Binding { mutable_; _ } = lookup name env in
  if mutable_ then replace name reference env
  else Error (Common.Violation ("assignment to immutable local " ^ name))
