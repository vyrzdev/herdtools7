[@@@warnerror "-42"]

module Source = Typed_ast.Representation.AST
module Target = Representation.AST

let lower_annotated_unop (op : Source.annotated_unop) : Target.annotated_unop =
  match op with
  | Source.BooleanNot -> Target.BooleanNot

let lower_annotated_binop (op : Source.annotated_binop)
    (left : Target.annotated_expr) (right : Target.annotated_expr) : Target.annotated_expr =
  match op with
  | Source.Add judgement ->
      Target.Binop (Target.Add (Judgement.lower_judgement judgement), left, right)
  | Source.BooleanAnd ->
      (* The result judgement is intrinsic. Keep the RHS inside the true branch
         so SSA lowering does not evaluate it before testing the condition. *)
      Target.Conditional (Target.BooleanUnconstrained, left, right, Target.BooleanLiteral false)

let rec lower_expression (expr : Source.annotated_expr) : Target.annotated_expr =
  match expr with
  | Source.IntegerLiteral value -> Target.IntegerLiteral value
  | Source.BooleanLiteral value -> Target.BooleanLiteral value
  | Source.Reference name -> Target.Reference name
  | Source.Unop (op, operand) ->
      Target.Unop (lower_annotated_unop op, lower_expression operand)
  | Source.Binop (op, left, right) ->
      let left = lower_expression left in
      let right = lower_expression right in
      lower_annotated_binop op left right
  | Source.Conditional (judgement, condition, if_true, if_false) ->
      Target.Conditional
        (Judgement.lower_judgement judgement,
         lower_expression condition,
         lower_expression if_true,
         lower_expression if_false)
  | Source.Arbitrary ty -> Target.Arbitrary (lower_source_type ty)

and lower_source_bound (bound : Source.source_bound) : Target.source_bound =
  match bound with
  | Source.Annotated expr -> Target.Annotated (lower_expression expr)
  | Source.RootAnnotated { judgement; expr } ->
      let judgement = Judgement.lower_judgement judgement in
      let expr = UnannotatedExpression.lower_unannotated_expression expr in
      Target.RootAnnotated { judgement; expr }

and lower_source_constraint (constraint_ : Source.source_constraint) :
    Target.source_constraint =
  match constraint_ with
  | Source.Exact bound -> Target.Exact (lower_source_bound bound)
  | Source.Range (lower, upper) ->
      Target.Range (lower_source_bound lower, lower_source_bound upper)

and lower_source_type (ty : Source.source_type) : Target.source_type =
  match ty with
  | Source.IntegerUnconstrained -> Target.IntegerUnconstrained
  | Source.BooleanUnconstrained -> Target.BooleanUnconstrained
  | Source.IntegerConstrained constraints ->
      Target.IntegerConstrained (List.map lower_source_constraint constraints)
