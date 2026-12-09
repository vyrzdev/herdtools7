[@@@warning "-42"]

module AST = Representation.AST

type error = Environment_error of Environment.error | Unsupported_loop

type ('return_kind, 'yield_shape) outcome = {
  returned : 'return_kind Return.t option;
  yielded : (Environment.t * 'yield_shape Sequence.t) option;
}

let pp_error formatter = function
  | Environment_error error -> Environment.pp_error formatter error
  | Unsupported_loop -> Format.pp_print_string formatter "Reachability analysis of loops is not implemented"

let (let*) = Result.bind
let lift result = Result.map_error (fun error -> Environment_error error) result
let no_outcome = { returned = None; yielded = None }

let bind_value ?report env result value =
  let* env, fact = lift (Operation.analyse_computation_with_environment ?report env value) in
  Report.value report result fact;
  if Fact.is_empty fact then Ok None
  else
    let env = Environment.add env result fact in
    Ok (Some (Environment.add_alias env result (Operation.result_reference value)))

(* A returning arm contributes no values at the join. Retain assumptions about
   outer values only from arms that can reach the continuation. *)
let merge_yields ~base left right = match left, right with
  | None, None -> None
  | Some (env, values), None | None, Some (env, values) ->
      Some (Environment.project ~base env, values)
  | Some (left_env, left), Some (right_env, right) ->
      Some (Environment.join ~base left_env right_env, Sequence.join left right)

let rec analyse : type r s.
    ?report:Report.t -> ?path:int list -> Environment.t -> (r, s) AST.body ->
    ((r, s) outcome, error) result =
 fun ?report ?(path = []) env body ->
  let* continuation, returned = statements ?report ~path ~index:0 env body.AST.statements in
  match continuation with
  | None -> Ok { returned; yielded = None }
  | Some env ->
      let* exit = analyse_exit ?report env body.AST.exit in
      Ok { exit with returned = Return.join_option returned exit.returned }

and statements : type r.
    ?report:Report.t -> path:int list -> index:int -> Environment.t -> r AST.body_statement list ->
    (Environment.t option * r Return.t option, error) result =
 fun ?report ~path ~index env -> function
  | [] -> Ok (Some env, None)
  | statement :: rest ->
      let* continuation, returned = match statement with
        | AST.LocalDecl { AST.result; value } ->
            let* env = bind_value ?report env result value in Ok (env, None)
        | AST.SourceDecl { AST.result; value; _ } ->
            let* env = bind_value ?report env result value in Ok (env, None)
        | AST.Conditional { condition; results; if_true; if_false } ->
            let* true_env, false_env = lift (Operation.split_condition ?report env condition) in
            let site = path @ [index] in
            Report.conditional report (Report.Statement site) true_env false_env;
            let branch arm env body = match env with
              | None -> Ok no_outcome
              | Some env -> analyse ?report ~path:(site @ [arm]) env body in
            let* if_true = branch 0 true_env if_true in
            let* if_false = branch 1 false_env if_false in
            let continuation = match merge_yields ~base:env if_true.yielded if_false.yielded with
              | None -> None
              | Some (env, facts) -> Some (Sequence.bind ?report env results facts) in
            Ok (continuation, Return.join_option if_true.returned if_false.returned)
        | AST.While _ -> Error Unsupported_loop
      in
      match continuation with
      | None -> Ok (None, returned)
      | Some env ->
          let* env, later_returns = statements ?report ~path ~index:(index + 1) env rest in
          Ok (env, Return.join_option returned later_returns)

and analyse_exit : type r s.
    ?report:Report.t -> Environment.t -> (r, s) AST.body_exit ->
    ((r, s) outcome, error) result =
 fun ?report env -> function
  | AST.Return computation ->
      let* fact = lift (Operation.analyse_computation ?report env computation) in
      let returned = if Fact.is_empty fact then None
        else Some (Return.of_value (Operation.result_reference computation).AST.kind fact) in
      Ok { returned; yielded = None }
  | AST.ProcedureReturn -> Ok { returned = Some Return.Procedure; yielded = None }
  | AST.Yield references ->
      let* facts = lift (Sequence.analyse env references) in
      Ok { returned = None;
           yielded = if Sequence.is_empty facts then None else Some (env, facts) }
  | AST.Unreachable -> Ok no_outcome
