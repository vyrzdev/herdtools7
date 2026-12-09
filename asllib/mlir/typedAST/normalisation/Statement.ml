module Source = Asllib.AST
module Target = Representation.AST

type _ return_kind =
  | Value : 'kind Target.kind -> 'kind return_kind
  | NoValue : Target.procedure_return return_kind

type error =
  | Violation of int
  | Unimplemented
  | Expression_error of Expression.error

let pp_error formatter = function
  | Violation reference -> Common.pp_error formatter (Common.Violation reference)
  | Unimplemented -> Common.pp_error formatter Common.Unimplemented
  | Expression_error error ->
      Format.fprintf formatter "Expression_error (%a)" Common.pp_error error

let (let*) = Result.bind

let normalise_statement_decl ~env keyword name source_type expr =
  let* Expression.Expression initialiser =
    Expression.normalise_source_expression ~env expr
    |> Result.map_error (fun error -> Expression_error error)
  in
  let declaration source_type initialiser =
    match keyword with
    | Source.LDK_Let -> Target.ImmutableDeclaration { name; source_type; initialiser }
    | Source.LDK_Var -> Target.MutableDeclaration { name; source_type; initialiser }
  in
  let* statement =
    match source_type with
    | None -> Ok (declaration None initialiser)
    | Some ty ->
        let* Expression.SourceType ty =
          Expression.normalise_source_type ~env ty
          |> Result.map_error (fun error -> Expression_error error)
        in
        let* initialiser =
          Expression.require_kind (Target.kind_of_source_type ty) initialiser
          |> Result.map_error (fun error -> Expression_error error)
        in
        Ok (declaration (Some ty) initialiser)
  in
  let binding = Environment.Binding (Target.kind_of_expression initialiser) in
  Ok (Environment.add name binding env, statement)

let normalise_statement_assignment ~env (target : Source.lexpr) expr =
  match target.Source.desc with
  | Source.LE_Var name -> (
      match Environment.find_opt name env, target.Source.ty_opt with
      | Some (Environment.Binding kind), Some annotation ->
          let* judgement =
            Term.normalise_annotation ~env kind annotation
            |> Result.map_error (fun error -> Expression_error error)
          in
          let* Expression.Expression value =
            Expression.normalise_source_expression ~env expr
            |> Result.map_error (fun error -> Expression_error error)
          in
          let* value =
            Expression.require_kind kind value
            |> Result.map_error (fun error -> Expression_error error)
          in
          Ok (env, Target.Assignment { name; judgement; value })
      | None, _ -> Error (Violation 46) (* Expected a declared local assignment target. *)
      | _, None -> Error (Violation 47) (* Expected annotation on assignment target after typing. *)
    )
  | _ -> Error Unimplemented

let rec normalise_statement : type k.
    env:Environment.t -> return_kind:k return_kind ->
    Source.stmt -> (Environment.t * k Target.statement, error) result =
 fun ~env ~return_kind stmt ->
  match stmt.Source.desc with
  | Source.S_Pass -> Ok (env, Target.Pass)
  | Source.S_Seq (first, second) ->
      let* env, first = normalise_statement ~env ~return_kind first in
      let* env, second = normalise_statement ~env ~return_kind second in
      Ok (env, Target.Sequence (first, second))
  | Source.S_Cond (condition, if_true, if_false) ->
      let* Expression.Expression condition =
        Expression.normalise_source_expression ~env condition
        |> Result.map_error (fun error -> Expression_error error)
      in
      let* condition =
        Expression.require_kind Target.Boolean condition
        |> Result.map_error (fun error -> Expression_error error)
      in
      (* Branch-local declarations must not escape into the other branch or beyond. *)
      let* _, if_true = normalise_statement ~env ~return_kind if_true in
      let* _, if_false = normalise_statement ~env ~return_kind if_false in
      Ok (env, Target.Conditional (condition, if_true, if_false))
  | Source.S_While (condition, limit, body) ->
      let* limit =
        match limit with
        | None -> Ok None
        | Some limit ->
            let* limit =
              Expression.normalise_integer_source_bound ~env limit
              |> Result.map_error (fun error -> Expression_error error)
            in
            Ok (Some limit)
      in
      let* Expression.Expression condition =
        Expression.normalise_source_expression ~env condition
        |> Result.map_error (fun error -> Expression_error error)
      in
      let* condition =
        Expression.require_kind Target.Boolean condition
        |> Result.map_error (fun error -> Expression_error error)
      in
      let* _, body = normalise_statement ~env ~return_kind body in
      Ok (env, Target.While { condition; limit; body })
  | Source.S_Decl (keyword, Source.LDI_Var name, source_type, Some expr) ->
      normalise_statement_decl ~env keyword name source_type expr
  | Source.S_Assign (target, expr) ->
      normalise_statement_assignment ~env target expr
  | Source.S_Return expr -> (
      match return_kind, expr with
      | Value kind, Some expr ->
          let* Expression.Expression expr =
            Expression.normalise_source_expression ~env expr
            |> Result.map_error (fun error -> Expression_error error)
          in
          let* expr =
            Expression.require_kind kind expr
            |> Result.map_error (fun error -> Expression_error error)
          in
          Ok (env, Target.Return expr)
      | NoValue, None -> Ok (env, Target.ProcedureReturn)
      | Value _, None | NoValue, Some _ -> Error (Violation 8) (* Function returns require a value; procedure returns must not carry one. *)
    )
  | _ -> Error Unimplemented
