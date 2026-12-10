[@@@warnerror "-42"]

module Source = Short_circuit.Representation.AST
module Target = Representation.AST

let (let*) = Result.bind

let materialise_operand env definitions (rhs : Target.annotated_operation) =
  match rhs with
  | Target.Reference result -> (definitions, result)
  | _ ->
      let result = Environment.fresh_identity env in
      (({ Target.result; rhs } : Target.annotated_definition) :: definitions, result)

let lower_annotated_unop (op : Source.annotated_unop) : Target.annotated_unop =
  match op with
  | Source.BooleanNot -> Target.BooleanNot

let lower_annotated_binop env (op : Source.annotated_binop) :
    (Target.annotated_binop, Common.error) result =
  match op with
  | Source.Add judgement ->
      let* judgement = Judgement.lower_judgement env judgement in
      Ok (Target.Add judgement)

let rec lower_expression env expr :
    (Target.annotated_computation, Common.error) result =
  let* definitions, yield = lower_expression_as_operation env [] expr in
  Ok { Target.definitions = List.rev definitions; yield }

and lower_expression_as_operation env definitions (expr : Source.annotated_expr) :
    (Target.annotated_definition list * Target.annotated_operation, Common.error) result =
  match expr with
  | Source.IntegerLiteral value -> Ok (definitions, Target.IntegerLiteral value)
  | Source.BooleanLiteral value -> Ok (definitions, Target.BooleanLiteral value)
  | Source.Reference name ->
      let* result = Environment.lookup env name in
      Ok (definitions, Target.Reference result)
  | Source.Unop (op, operand) ->
      let* definitions, operand = lower_expression_as_operation env definitions operand in
      let definitions, operand = materialise_operand env definitions operand in
      Ok (definitions, Target.Unop (lower_annotated_unop op, operand))
  | Source.Binop (op, left, right) ->
      let* definitions, left = lower_expression_as_operation env definitions left in
      let definitions, left = materialise_operand env definitions left in
      let* definitions, right = lower_expression_as_operation env definitions right in
      let definitions, right = materialise_operand env definitions right in
      let* op = lower_annotated_binop env op in
      Ok (definitions, Target.Binop (op, left, right))
  | Source.Conditional (judgement, condition, if_true, if_false) ->
      let* definitions, condition = lower_expression_as_operation env definitions condition in
      let definitions, condition = materialise_operand env definitions condition in
      let* if_true = lower_expression env if_true in
      let* if_false = lower_expression env if_false in
      let* judgement = Judgement.lower_judgement env judgement in
      Ok (definitions, Target.Conditional (judgement, condition, if_true, if_false))
  | Source.Arbitrary ty ->
      let* ty = lower_source_type env ty in
      Ok (definitions, Target.Arbitrary ty)

and lower_source_bound env (bound : Source.source_bound) :
    (Target.source_bound, Common.error) result =
  match bound with
  | Source.Annotated expr ->
      let* computation = lower_expression env expr in
      Ok (Target.Annotated computation)
  | Source.RootAnnotated { judgement; expr } ->
      let* judgement = Judgement.lower_judgement env judgement in
      let* computation = UnannotatedExpression.lower_unannotated_expression env expr in
      Ok (Target.RootAnnotated { judgement; computation })

and lower_source_type env (ty : Source.source_type) :
    (Target.source_type, Common.error) result =
  match ty with
  | Source.BooleanUnconstrained -> Ok Target.BooleanUnconstrained
  | Source.IntegerUnconstrained -> Ok Target.IntegerUnconstrained
  | Source.IntegerConstrained constraints ->
      let lower_constraint = function
        | Source.Exact bound ->
            let* bound = lower_source_bound env bound in
            Ok (Target.Exact bound)
        | Source.Range (lower, upper) ->
            let* lower = lower_source_bound env lower in
            let* upper = lower_source_bound env upper in
            Ok (Target.Range (lower, upper))
      in
      let* constraints = Common.map_result lower_constraint constraints in
      Ok (Target.IntegerConstrained constraints)
