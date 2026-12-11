module Source = Typed_ast.Representation.AST
module Target = Representation.AST

let lower_assignment_target (target : Source.assignment_target) : Target.assignment_target =
  match target with
  | Source.Variable name -> Target.Variable name

let rec lower_statement (statement : Source.statement) : Target.statement =
  match statement with
  | Source.Pass -> Target.Pass
  | Source.Sequence (first, second) ->
      Target.Sequence (lower_statement first, lower_statement second)
  | Source.Conditional { condition; if_true; if_false } ->
      Target.Conditional {
        condition = AnnotatedExpression.lower_expression condition;
        if_true = lower_statement if_true;
        if_false = lower_statement if_false;
      }
  | Source.ImmutableDeclaration { name; initialiser } ->
      Target.ImmutableDeclaration { name; initialiser = AnnotatedExpression.lower_expression initialiser }
  | Source.MutableDeclaration { name; initialiser } ->
      Target.MutableDeclaration { name; initialiser = AnnotatedExpression.lower_expression initialiser }
  | Source.MutableAssignment { target; rhs } ->
      Target.MutableAssignment {
        target = lower_assignment_target target;
        rhs = AnnotatedExpression.lower_expression rhs;
      }
  | Source.FunctionReturn expr -> Target.FunctionReturn (AnnotatedExpression.lower_expression expr)
  | Source.ProcedureReturn -> Target.ProcedureReturn
