module Source = Typed_ast.Representation.AST
module Names = Set.Make (String)

(* Header references must exist before lowering the condition or body.
   Declarations cannot shadow an incoming local, so names suffice here. *)
let rec scan : type k. k Source.statement -> Names.t * bool = function
  | Source.Pass | Source.ImmutableDeclaration _ | Source.MutableDeclaration _ ->
      (Names.empty, true)
  | Source.Assignment { name; _ } -> (Names.singleton name, true)
  | Source.Return _ | Source.ProcedureReturn -> (Names.empty, false)
  | Source.Sequence (first, second) ->
      let first_names, continues = scan first in
      if not continues then (first_names, false)
      else
        let second_names, continues = scan second in
        (Names.union first_names second_names, continues)
  | Source.Conditional (_, if_true, if_false) ->
      let true_names, true_continues = scan if_true in
      let false_names, false_continues = scan if_false in
      (Names.union true_names false_names, true_continues || false_continues)
  | Source.While { body; _ } ->
      let names, _ = scan body in
      (names, true)

let outer_bindings ~env body =
  let names, _ = scan body in
  Environment.bindings env
  |> List.filter (fun (name, _) -> Names.mem name names)
