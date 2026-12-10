module Source = Typed_ast.Representation.AST
module Target = Representation.AST

(* Every supported TypedAST form has a lowering; this stage cannot fail. *)
let lower_declaration (declaration : Source.declaration) : Target.declaration =
  match declaration with
  | Source.Function { name; body } ->
      Target.Function { name; body = Statement.lower_statement body }
  | Source.Procedure { name; body } ->
      Target.Procedure { name; body = Statement.lower_statement body }
