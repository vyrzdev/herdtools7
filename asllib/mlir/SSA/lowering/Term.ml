[@@@warnerror "-42"]

module Source = Short_circuit.Representation.AST
module Target = Representation.AST

let (let*) = Result.bind

let materialise_operand env definitions (operation : Target.term_operation) =
  match operation with
  | Target.Reference result -> (definitions, result)
  | _ ->
      let result = Environment.fresh_identity env in
      (({ Target.result; operation } : Target.term_definition) :: definitions, result)

let lower_term_unop (op : Source.term_unop) : Target.term_unop =
  match op with
  | Source.BooleanNot -> Target.BooleanNot

let lower_term_binop (op : Source.term_binop) : Target.term_binop =
  match op with
  | Source.Add -> Target.Add
  | Source.Mul -> Target.Mul
  | Source.BooleanAnd -> Target.BooleanAnd

let rec lower_term env term : (Target.term_computation, Common.error) result =
  let rec lower definitions (term : Source.term) :
      (Target.term_definition list * Target.term_operation, Common.error) result =
    match term with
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
        Ok (definitions, Target.Unop (lower_term_unop op, operand))
    | Source.Binop (op, left, right) ->
        let* definitions, left = lower definitions left in
        let definitions, left = materialise_operand env definitions left in
        let* definitions, right = lower definitions right in
        let definitions, right = materialise_operand env definitions right in
        Ok (definitions, Target.Binop (lower_term_binop op, left, right))
    | Source.Conditional (condition, if_true, if_false) ->
        let* definitions, condition = lower definitions condition in
        let definitions, condition = materialise_operand env definitions condition in
        let* if_true = lower_term env if_true in
        let* if_false = lower_term env if_false in
        Ok (definitions, Target.Conditional (condition, if_true, if_false))
  in
  let* definitions, yield = lower [] term in
  Ok ({ Target.definitions = List.rev definitions; yield } : Target.term_computation)
