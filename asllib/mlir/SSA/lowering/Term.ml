(* Operation types intentionally select the overloaded constructors. *)
[@@@warning "-42"]

module Source = Typed_ast.Representation.AST
module Target = Representation.AST

let (let*) = Result.bind

let lower ~supply ~env term =
  let define : type k.
      k Target.kind -> k Target.term_operation -> Target.term_definition list ->
      Target.term_definition list * k Target.reference =
   fun kind operation definitions ->
    let reference = Common.fresh supply kind in
    (Target.Definition { id = reference.Target.id; operation } :: definitions,
     reference)
  in
  let rec lower : type k.
      k Source.term -> (k Target.term_computation, Common.error) result =
   fun term ->
    let* definitions, reference = flatten [] term in
    match definitions with
    | [] -> Ok (Target.Reference reference : k Target.term_computation)
    | _ -> Ok (Target.Computation {
        definitions = List.rev definitions; yield = reference;
      } : k Target.term_computation)
  and flatten : type k.
      Target.term_definition list -> k Source.term ->
      (Target.term_definition list * k Target.reference, Common.error) result =
   fun definitions -> function
    | Source.IntegerLiteral value ->
        Ok (define Target.Integer (Target.Constant (Target.IntegerLiteral value)) definitions)
    | Source.BooleanLiteral value ->
        Ok (define Target.Boolean (Target.Constant (Target.BooleanLiteral value)) definitions)
    | Source.Reference (kind, name) ->
        let* reference = Environment.find kind name env in
        Ok (definitions, reference)
    | Source.IntegerAdd (left, right) ->
        let* definitions, left = flatten definitions left in
        let* definitions, right = flatten definitions right in
        Ok (define Target.Integer (Target.IntegerAdd (left, right)) definitions)
    | Source.IntegerMul (left, right) ->
        let* definitions, left = flatten definitions left in
        let* definitions, right = flatten definitions right in
        Ok (define Target.Integer (Target.IntegerMul (left, right)) definitions)
    | Source.BooleanNot operand ->
        let* definitions, operand = flatten definitions operand in
        Ok (define Target.Boolean (Target.BooleanNot operand) definitions)
    | Source.IntegerEqual (left, right) ->
        let* definitions, left = flatten definitions left in
        let* definitions, right = flatten definitions right in
        Ok (define Target.Boolean (Target.IntegerEqual (left, right)) definitions)
    | Source.BooleanEqual (left, right) ->
        let* definitions, left = flatten definitions left in
        let* definitions, right = flatten definitions right in
        Ok (define Target.Boolean (Target.BooleanEqual (left, right)) definitions)
    | Source.Conditional (condition, if_true, if_false) ->
        let* definitions, condition = flatten definitions condition in
        let* if_true' = lower if_true in
        let* if_false' = lower if_false in
        Ok (define (Source.kind_of_term if_true)
          (Target.Conditional (condition, if_true', if_false')) definitions)
  in
  lower term

let lower_judgement : type k.
    supply:Common.supply -> env:Environment.t -> k Source.typing_judgement ->
    (k Target.typing_judgement, Common.error) result =
 fun ~supply ~env -> function
  | Source.IntegerUnconstrained -> Ok Target.IntegerUnconstrained
  | Source.BooleanUnconstrained -> Ok Target.BooleanUnconstrained
  | Source.IntegerConstrained ranges ->
      let rec lower_ranges = function
        | [] -> Ok []
        | (lower_bound, upper_bound) :: rest ->
            let* lower_bound = lower ~supply ~env lower_bound in
            let* upper_bound = lower ~supply ~env upper_bound in
            let* rest = lower_ranges rest in
            Ok ((lower_bound, upper_bound) :: rest)
      in
      let* ranges = lower_ranges ranges in
      Ok (Target.IntegerConstrained ranges : k Target.typing_judgement)

let rec erase_annotations : type k.
    k Source.annotated_expr -> (k Source.term, Common.error) result = function
  | Source.IntegerLiteral value -> Ok (Source.IntegerLiteral value)
  | Source.BooleanLiteral value -> Ok (Source.BooleanLiteral value)
  | Source.Reference (judgement, name) ->
      Ok (Source.Reference (Source.kind_of_typing_judgement judgement, name) : k Source.term)
  | Source.IntegerAdd (_, left, right) ->
      let* left = erase_annotations left in
      let* right = erase_annotations right in
      Ok (Source.IntegerAdd (left, right) : k Source.term)
  | Source.BooleanNot (_, operand) ->
      let* operand = erase_annotations operand in
      Ok (Source.BooleanNot operand : k Source.term)
  | Source.IntegerEqual (_, left, right) ->
      let* left = erase_annotations left in
      let* right = erase_annotations right in
      Ok (Source.IntegerEqual (left, right) : k Source.term)
  | Source.BooleanEqual (_, left, right) ->
      let* left = erase_annotations left in
      let* right = erase_annotations right in
      Ok (Source.BooleanEqual (left, right) : k Source.term)
  | Source.Conditional (_, condition, if_true, if_false) ->
      let* condition = erase_annotations condition in
      let* if_true = erase_annotations if_true in
      let* if_false = erase_annotations if_false in
      Ok (Source.Conditional (condition, if_true, if_false) : k Source.term)
  | Source.Arbitrary _ ->
      Error (Common.Violation "ARBITRARY in a symbolic bound")

let lower_bound ~supply ~env = function
  | Source.RootAnnotated (_, term) -> lower ~supply ~env term
  | Source.Annotated expression ->
      let* term = erase_annotations expression in
      lower ~supply ~env term
