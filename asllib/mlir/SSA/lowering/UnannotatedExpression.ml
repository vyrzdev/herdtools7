[@@@warnerror "-42"]

module Source = Short_circuit.Representation.AST
module Target = Representation.AST

let (let*) = Result.bind

let lower_unannotated_unop (op : Source.unannotated_unop) : Target.unannotated_unop =
  match op with
  | Source.BooleanNot -> Target.BooleanNot

let lower_unannotated_binop (op : Source.unannotated_binop) : Target.unannotated_binop =
  match op with
  | Source.Add -> Target.Add
  | Source.Mul -> Target.Mul

let rec lower_unannotated_expression env expr :
    (Target.unannotated_computation, Common.error) result =
  let* definitions, yield = lower_expression_as_operation env [] expr in
  Ok { Target.definitions = List.rev definitions; yield }

and lower_expression_as_operation env definitions (expr : Source.unannotated_expr) :
    (Target.unannotated_definition list * Target.unannotated_operation, Common.error) result =
  (* Normalisation makes a RootAnnotated bound compound. Operand and branch
     lowering handle their own references. This match relies on that invariant. *)
  (match expr with
  | Source.IntegerLiteral value ->
      Ok (definitions, Target.IntegerLiteral value)
  | Source.BooleanLiteral value ->
      Ok (definitions, Target.BooleanLiteral value)
  | Source.Unop (op, operand) ->
      let* definitions, operand = lower_operand env definitions operand in
      Ok (definitions, Target.Unop (lower_unannotated_unop op, operand))
  | Source.Binop (op, left, right) ->
      let* definitions, left = lower_operand env definitions left in
      let* definitions, right = lower_operand env definitions right in
      Ok (definitions, Target.Binop (lower_unannotated_binop op, left, right))
  | Source.Conditional (condition, if_true, if_false) ->
      let* definitions, condition = lower_operand env definitions condition in
      let* if_true = lower_branch env if_true in
      let* if_false = lower_branch env if_false in
      Ok (definitions, Target.Conditional (condition, if_true, if_false)))
  [@warning "-8"]

and lower_operand env definitions (expr : Source.unannotated_expr) :
    (Target.unannotated_definition list * Target.source_identity, Common.error) result =
  match expr with
  | Source.Reference name ->
      let* result = Environment.lookup env name in
      Ok (definitions, result)
  | _ ->
      let* definitions, operation = lower_expression_as_operation env definitions expr in
      let result = Environment.fresh_source_identity env in
      Ok (({ Target.result; operation } : Target.unannotated_definition) :: definitions, result)

and lower_branch env (expr : Source.unannotated_expr) :
    (Target.unannotated_branch, Common.error) result =
  match expr with
  | Source.Reference name ->
      let* result = Environment.lookup env name in
      Ok (Target.Reference result)
  | _ ->
      let* computation = lower_unannotated_expression env expr in
      Ok (Target.UnannotatedComputation computation)
