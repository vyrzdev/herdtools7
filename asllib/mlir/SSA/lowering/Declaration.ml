module Source = Typed_ast.Representation.AST
module Target = Representation.AST

let (let*) = Result.bind

let lower ~supply (declaration : Source.declaration) :
    (Target.declaration, Common.error) result =
  let env = Environment.empty in
  match declaration with
  | Source.Function { name; return_type; body } ->
      let* return_type = Computation.lower_source_type ~supply ~env return_type in
      let* body = Body.lower ~supply ~env ~fallthrough:None body in
      Ok (Target.Function { name; return_type; body })
  | Source.Procedure { name; body } ->
      let* body = Body.lower ~supply ~env ~fallthrough:(Some Target.ProcedureReturn) body in
      Ok (Target.Procedure { name; body })
