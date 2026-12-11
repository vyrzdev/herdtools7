module Source = Short_circuit.Representation.AST
module Target = Representation.AST

type error = Common.error

let pp_error = Common.pp_error

let (let*) = Result.bind

let lower_declaration (declaration : Source.declaration) :
    (Target.declaration, error) result =
  let env = Environment.create () in
  match declaration with
  | Source.Function { name; body } ->
      let* body = Statement.lower_subprogram_body env body in
      (match body with
      | Statement.Complete body -> Ok (Target.Function { name; body })
      | Statement.AwaitingTerminator _ -> Error Common.Missing_function_return)
  | Source.Procedure { name; body } ->
      let* body = Statement.lower_subprogram_body env body in
      let body =
        match body with
        | Statement.Complete body -> body
        | Statement.AwaitingTerminator operations ->
            { Target.operations; terminator = Target.ProcedureReturn }
      in
      Ok (Target.Procedure { name; body })
