[@@@warnerror "-42"]

module Source = Short_circuit.Representation.AST
module Target = Representation.AST

let (let*) = Result.bind

let lower_judgement env (judgement : Source.typing_judgement) :
    (Target.typing_judgement, Common.error) result =
  match judgement with
  | Source.BooleanUnconstrained -> Ok (Target.BooleanUnconstrained : Target.typing_judgement)
  | Source.IntegerUnconstrained -> Ok (Target.IntegerUnconstrained : Target.typing_judgement)
  | Source.IntegerConstrained ranges ->
      let lower_range (lower, upper) =
        let* lower = Term.lower_term env lower in
        let* upper = Term.lower_term env upper in
        Ok (lower, upper)
      in
      let* ranges = Common.map_result lower_range ranges in
      Ok (Target.IntegerConstrained ranges : Target.typing_judgement)
