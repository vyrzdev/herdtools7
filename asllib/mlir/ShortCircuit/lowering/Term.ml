[@@@warnerror "-42"]

module Source = Typed_ast.Representation.AST
module Target = Representation.AST

let lower_term_unop (op : Source.term_unop) : Target.term_unop =
  match op with
  | Source.BooleanNot -> Target.BooleanNot

let lower_term_binop (op : Source.term_binop) : Target.term_binop =
  match op with
  | Source.Add -> Target.Add
  | Source.Mul -> Target.Mul
  | Source.BooleanAnd ->
      (* Terms are not executed in the resulting program, so preserving conditional
         evaluation does not require a rewrite here.
         TODO: Evaluate this against a real term consumer. Rewriting conjunction
         to Conditional removes an operator form, but applying BooleanAnd directly
         may be just as easy for the consumer. *)
      Target.BooleanAnd

(* Preserve term operators; this stage only materialises executable short circuits. *)
let rec lower_term (term : Source.term) : Target.term =
  match term with
  | Source.IntegerLiteral value -> Target.IntegerLiteral value
  | Source.BooleanLiteral value -> Target.BooleanLiteral value
  | Source.Reference name -> Target.Reference name
  | Source.Unop (op, operand) ->
      Target.Unop (lower_term_unop op, lower_term operand)
  | Source.Binop (op, left, right) ->
      Target.Binop (lower_term_binop op, lower_term left, lower_term right)
  | Source.Conditional (condition, if_true, if_false) ->
      Target.Conditional (lower_term condition, lower_term if_true, lower_term if_false)
