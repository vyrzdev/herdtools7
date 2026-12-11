module Source = Asllib.AST
module Target = Representation.AST

type error =
  | Unimplemented
  | Expression_error of AnnotatedExpression.error

let pp_error formatter = function
  | Unimplemented -> Common.pp_error formatter Common.Unimplemented
  | Expression_error error ->
      Format.fprintf formatter "Expression_error (%a)" Common.pp_error error

let (let*) = Result.bind

let normalise_statement_decl keyword name expr =
  let* initialiser =
    AnnotatedExpression.normalise_source_expression expr
    |> Result.map_error (fun error -> Expression_error error)
  in
  let statement =
    match keyword with
    (* TODO: For now, We drop declared types from declarations! they are of questionable value. *)
    (* Typing has established that the values admitted by the initialisers typing_judgement \subseteq the values admitted by a declared type (if present) *)
    | Source.LDK_Let -> Target.ImmutableDeclaration { name; initialiser }
    | Source.LDK_Var -> Target.MutableDeclaration { name; initialiser }
  in
  Ok statement

let normalise_assignment_target (target: Source.lexpr) =
  (* TODO: For now, We drop typing-judgements from assignment targets, they are of questionable value. *)
  match target.Source.desc with
  | Source.LE_Var name -> Ok (Target.Variable (name))
  | _ -> Error (Unimplemented)

let rec normalise_statement (stmt : Source.stmt) =
  match stmt.Source.desc with
  | Source.S_Pass -> Ok Target.Pass
  | Source.S_Seq (first, second) ->
      let* first = normalise_statement first in
      let* second = normalise_statement second in
      Ok (Target.Sequence (first, second))
  | Source.S_Cond (condition, if_true, if_false) ->
      let* condition =
        AnnotatedExpression.normalise_source_expression condition
        |> Result.map_error (fun error -> Expression_error error)
      in
      let* if_true = normalise_statement if_true in
      let* if_false = normalise_statement if_false in
      Ok (Target.Conditional { condition; if_true; if_false })
  | Source.S_Decl (keyword, Source.LDI_Var name, _, Some expr) ->
      normalise_statement_decl keyword name expr
  | Source.S_Return (Some expr) ->
      let* expr =
        AnnotatedExpression.normalise_source_expression expr
        |> Result.map_error (fun error -> Expression_error error)
      in
      Ok (Target.FunctionReturn expr)
  | Source.S_Return None -> Ok Target.ProcedureReturn
  | Source.S_Assign (target, rhs) ->
    let* target = normalise_assignment_target target in
    let* rhs = AnnotatedExpression.normalise_source_expression rhs
      |> Result.map_error (fun error -> Expression_error error)
    in
    Ok (Target.MutableAssignment {target; rhs})

  | _ -> Error Unimplemented
