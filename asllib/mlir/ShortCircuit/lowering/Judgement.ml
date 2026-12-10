[@@@warnerror "-42"]

module Source = Typed_ast.Representation.AST
module Target = Representation.AST

let lower_judgement (judgement : Source.typing_judgement) : Target.typing_judgement =
  match judgement with
  | Source.IntegerUnconstrained -> Target.IntegerUnconstrained
  | Source.BooleanUnconstrained -> Target.BooleanUnconstrained
  | Source.IntegerConstrained ranges ->
      let lower_range (lower, upper) =
        (Term.lower_term lower, Term.lower_term upper)
      in
      Target.IntegerConstrained (List.map lower_range ranges)
