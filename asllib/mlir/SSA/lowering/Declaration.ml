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
      let* operations, terminator = Statement.lower_statement env body in
      (match terminator with
      | Some terminator ->
          Ok (Target.Function { name; body = { Target.operations; terminator } })
      | None -> Error Common.Missing_function_return)
  | Source.Procedure { name; body } ->
      let* operations, terminator = Statement.lower_statement env body in
      let terminator = Option.value ~default:Target.ProcedureReturn terminator in
      Ok (Target.Procedure { name; body = { Target.operations; terminator } })
