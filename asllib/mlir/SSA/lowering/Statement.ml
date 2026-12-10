module Source = Short_circuit.Representation.AST
module Target = Representation.AST

let (let*) = Result.bind

let emit_local_decl env name expr =
  (* Resolve the RHS and its judgements before changing the source binding. *)
  let* rhs = AnnotatedExpression.lower_expression env expr in
  let result = Environment.fresh_identity env in
  Environment.bind env name result;
  Ok (Target.LocalDecl (result, rhs))

(* The pending list flattens sequences without repeatedly appending operations. *)
let lower_statement env body =
  let rec lower operations (pending : Source.statement list) =
    match pending with
    | [] -> Ok (List.rev operations, None)
    | Source.Pass :: rest -> lower operations rest
    | Source.Sequence (first, second) :: rest ->
        lower operations (first :: second :: rest)
    | Source.ImmutableDeclaration { name; initialiser } :: rest
    | Source.MutableDeclaration { name; initialiser } :: rest ->
        let* operation = emit_local_decl env name initialiser in
        lower (operation :: operations) rest
    | Source.MutableAssignment { target = Source.Variable name; rhs } :: rest ->
        let* operation = emit_local_decl env name rhs in
        lower (operation :: operations) rest
    | Source.FunctionReturn expr :: _ ->
        let* computation = AnnotatedExpression.lower_expression env expr in
        Ok (List.rev operations, Some (Target.FunctionReturn computation))
    | Source.ProcedureReturn :: _ ->
        Ok (List.rev operations, Some Target.ProcedureReturn)
  in
  lower [] [ body ]
