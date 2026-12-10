[@@@warnerror "-42"]

module Source = Typed_ast.Representation.AST
module Target = Representation.AST

let lower_unannotated_unop (op : Source.unannotated_unop) : Target.unannotated_unop =
  match op with
  | Source.BooleanNot -> Target.BooleanNot

let lower_unannotated_binop (op : Source.unannotated_binop)
    (left : Target.unannotated_expr) (right : Target.unannotated_expr) : Target.unannotated_expr =
  match op with
  | Source.Add -> Target.Binop (Target.Add, left, right)
  | Source.Mul -> Target.Binop (Target.Mul, left, right)
  | Source.BooleanAnd ->
      Target.Conditional (left, right, Target.BooleanLiteral false)

let rec lower_unannotated_expression (expr : Source.unannotated_expr) :
    Target.unannotated_expr =
  match expr with
  | Source.IntegerLiteral value -> Target.IntegerLiteral value
  | Source.BooleanLiteral value -> Target.BooleanLiteral value
  | Source.Reference name -> Target.Reference name
  | Source.Unop (op, operand) ->
      Target.Unop (lower_unannotated_unop op, lower_unannotated_expression operand)
  | Source.Binop (op, left, right) ->
      let left = lower_unannotated_expression left in
      let right = lower_unannotated_expression right in
      lower_unannotated_binop op left right
  | Source.Conditional (condition, if_true, if_false) ->
      Target.Conditional
        (lower_unannotated_expression condition,
         lower_unannotated_expression if_true,
         lower_unannotated_expression if_false)
