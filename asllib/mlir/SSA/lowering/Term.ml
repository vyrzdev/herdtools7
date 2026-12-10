[@@@warnerror "-42"]

module Source = Typed_ast.Representation.AST
module Target = Representation.AST

let (let*) = Result.bind

let materialise_operand env definitions (operation : Target.term_operation) =
  match operation with
  | Target.Reference result -> (definitions, result)
  | _ ->
      let result = Environment.fresh_reference env in
      (({ Target.result; operation } : Target.term_definition) :: definitions, result)

let lower_term_binop (op : Source.term_binop) : Target.term_binop =
  match op with
  | Source.Add -> Target.Add
  | Source.Mul -> Target.Mul

let lower_term env term : (Target.term_computation, Common.error) result =
  let rec lower definitions (term : Source.term) :
      (Target.term_definition list * Target.term_operation, Common.error) result =
    match term with
    | Source.Reference name ->
        let* result = Environment.lookup env name in
        Ok (definitions, Target.Reference result)
    | Source.IntegerLiteral value ->
        Ok (definitions, Target.IntegerLiteral value)
    | Source.Binop (op, left, right) ->
        let* definitions, left = lower definitions left in
        let definitions, left = materialise_operand env definitions left in
        let* definitions, right = lower definitions right in
        let definitions, right = materialise_operand env definitions right in
        Ok (definitions, Target.Binop (lower_term_binop op, left, right))
  in
  let* definitions, yield = lower [] term in
  Ok ({ Target.definitions = List.rev definitions; yield } : Target.term_computation)
