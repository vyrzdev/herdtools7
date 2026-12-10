[@@@warnerror "-42"]

module Source = Short_circuit.Representation.AST
module Target = Representation.AST

let (let*) = Result.bind

let lower_term_unop (op : Source.term_unop) : Target.term_unop =
  match op with
  | Source.BooleanNot -> Target.BooleanNot

let lower_term_binop (op : Source.term_binop) : Target.term_binop =
  match op with
  | Source.Add -> Target.Add
  | Source.Mul -> Target.Mul
  | Source.BooleanAnd -> Target.BooleanAnd

(* Each judgement bound owns a term namespace, shared with its nested regions.
   Resolving source names must not consume executable identities. *)
let lower_term env term : (Target.term_computation, Common.error) result =
  let next_term_identity = ref 0 in
  let materialise_operand definitions operation =
    let result = Target.TermIdentity !next_term_identity in
    incr next_term_identity;
    (({ Target.result; operation } : Target.term_definition) :: definitions, result)
  in
  let rec lower_computation term =
    let rec lower definitions (term : Source.term) :
        (Target.term_definition list * Target.term_operation, Common.error) result =
      match term with
      | Source.Reference name ->
          let* result = Environment.lookup env name in
          Ok (definitions, Target.SourceReference result)
      | Source.IntegerLiteral value ->
          Ok (definitions, Target.IntegerLiteral value)
      | Source.BooleanLiteral value ->
          Ok (definitions, Target.BooleanLiteral value)
      | Source.Unop (op, operand) ->
          let* definitions, operand = lower definitions operand in
          let definitions, operand = materialise_operand definitions operand in
          Ok (definitions, Target.Unop (lower_term_unop op, operand))
      | Source.Binop (op, left, right) ->
          let* definitions, left = lower definitions left in
          let definitions, left = materialise_operand definitions left in
          let* definitions, right = lower definitions right in
          let definitions, right = materialise_operand definitions right in
          Ok (definitions, Target.Binop (lower_term_binop op, left, right))
      | Source.Conditional (condition, if_true, if_false) ->
          let* definitions, condition = lower definitions condition in
          let definitions, condition = materialise_operand definitions condition in
          let* if_true = lower_computation if_true in
          let* if_false = lower_computation if_false in
          Ok (definitions, Target.Conditional (condition, if_true, if_false))
    in
    let* definitions, yield = lower [] term in
    Ok ({ Target.definitions = List.rev definitions; yield } : Target.term_computation)
  in
  lower_computation term
