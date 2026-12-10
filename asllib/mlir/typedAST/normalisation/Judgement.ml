(* Constructor disambiguation is intentional; keep warning 42 nonfatal. *)
[@@@warnerror "-42"]

module Source = Asllib.AST
module Target = Representation.AST

type error = Common.error

let (let*) = Result.bind

(* Convert typing judgements here. Their bounds use the unannotated term
   language. *)
let normalise_integer_constraint = function
  | Source.Constraint_Exact expr ->
      let* term = Term.normalise_term expr in
      Ok (term, term)
  | Source.Constraint_Range (lower, upper) ->
      let* lower = Term.normalise_term lower in
      let* upper = Term.normalise_term upper in
      Ok (lower, upper)

let rec normalise_integer_constraints = function
  | [] -> Ok []
  | constraint_ :: rest ->
      let* range = normalise_integer_constraint constraint_ in
      let* rest = normalise_integer_constraints rest in
      Ok (range :: rest)

let normalise (annotation : Source.ty) :
    (Target.typing_judgement, error) result =
  match annotation.Source.desc with
  | Source.T_Bool -> Ok Target.BooleanUnconstrained
  | Source.T_Int constraint_kind -> (
      match constraint_kind with
      | Source.UnConstrained -> Ok Target.IntegerUnconstrained
      | Source.WellConstrained (constraints, precision) -> (
          match precision with
          | Source.Precision_Full ->
              let* constraints = normalise_integer_constraints constraints in
              Ok (Target.IntegerConstrained constraints : Target.typing_judgement)
          | Source.Precision_Lost _ -> Error Common.PrecisionLoss
        )
      | Source.PendingConstrained -> Error (Common.Violation 2)
      | Source.Parameterized _ -> Error Common.Unimplemented
    )
  | _ -> Error Common.Unimplemented
