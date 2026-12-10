[@@@warnerror "-42"]

module Source = Short_circuit.Representation.AST
module Target = Representation.AST

let (let*) = Result.bind

let materialise_operand env definitions (operation : Target.unannotated_operation) =
  match operation with
  | Target.Reference result -> (definitions, result)
  | _ ->
      let result = Environment.fresh_identity env in
      (({ Target.result; operation } : Target.unannotated_definition) :: definitions, result)

let lower_unannotated_unop (op : Source.unannotated_unop) : Target.unannotated_unop =
  match op with
  | Source.BooleanNot -> Target.BooleanNot

let lower_unannotated_binop (op : Source.unannotated_binop) : Target.unannotated_binop =
  match op with
  | Source.Add -> Target.Add
  | Source.Mul -> Target.Mul

let rec lower_unannotated_expression env expr :
    (Target.unannotated_computation, Common.error) result =
  let rec lower definitions (expr : Source.unannotated_expr) :
      (Target.unannotated_definition list * Target.unannotated_operation, Common.error) result =
    match expr with
    | Source.Reference name ->
        let* result = Environment.lookup env name in
        Ok (definitions, Target.Reference result)
    | Source.IntegerLiteral value ->
        Ok (definitions, Target.IntegerLiteral value)
    | Source.BooleanLiteral value ->
        Ok (definitions, Target.BooleanLiteral value)
    | Source.Unop (op, operand) ->
        let* definitions, operand = lower definitions operand in
        let definitions, operand = materialise_operand env definitions operand in
        Ok (definitions, Target.Unop (lower_unannotated_unop op, operand))
    | Source.Binop (op, left, right) ->
        let* definitions, left = lower definitions left in
        let definitions, left = materialise_operand env definitions left in
        let* definitions, right = lower definitions right in
        let definitions, right = materialise_operand env definitions right in
        Ok (definitions, Target.Binop (lower_unannotated_binop op, left, right))
    | Source.Conditional (condition, if_true, if_false) ->
        let* definitions, condition = lower definitions condition in
        let definitions, condition = materialise_operand env definitions condition in
        let* if_true = lower_unannotated_expression env if_true in
        let* if_false = lower_unannotated_expression env if_false in
        Ok (definitions, Target.Conditional (condition, if_true, if_false))
  in
  let* definitions, yield = lower [] expr in
  Ok ({ Target.definitions = List.rev definitions; yield } : Target.unannotated_computation)
