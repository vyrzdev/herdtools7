(* Operation types intentionally select the overloaded constructors. *)
[@@@warning "-42"]

module Source = Typed_ast.Representation.AST
module Target = Representation.AST

let (let*) = Result.bind

let reference_of_expression = function
  | Target.UnannotatedReference reference -> reference
  | Target.AnnotatedReference { reference; _ } -> reference

let lower_type_judgement : type k.
    supply:Common.supply -> env:Environment.t -> k Source.source_type ->
    (k Target.typing_judgement, Common.error) result =
 fun ~supply ~env -> function
  | Source.IntegerUnconstrained -> Ok Target.IntegerUnconstrained
  | Source.BooleanUnconstrained -> Ok Target.BooleanUnconstrained
  | Source.IntegerConstrained ranges ->
      let rec lower_ranges = function
        | [] -> Ok []
        | (lower, upper) :: rest ->
            let* lower = Term.lower_bound ~supply ~env lower in
            let* upper = Term.lower_bound ~supply ~env upper in
            let* rest = lower_ranges rest in
            Ok ((lower, upper) :: rest)
      in
      let* ranges = lower_ranges ranges in
      Ok (Target.IntegerConstrained ranges : k Target.typing_judgement)

let rec lower_annotated : type k.
    supply:Common.supply -> env:Environment.t -> k Source.annotated_expr ->
    (k Target.annotated_computation, Common.error) result =
 fun ~supply ~env expression ->
  let define : type v.
      v Target.kind -> v Target.annotated_operation -> v Target.typing_judgement ->
      Target.annotated_definition list ->
      Target.annotated_definition list * v Target.expression_reference =
   fun kind operation judgement definitions ->
    let reference = Common.fresh supply kind in
    (Target.Definition { id = reference.Target.id; operation; judgement } :: definitions,
     Target.UnannotatedReference reference)
  in
  let rec flatten : type v.
      Target.annotated_definition list -> v Source.annotated_expr ->
      (Target.annotated_definition list * v Target.expression_reference, Common.error) result =
   fun definitions -> function
    | Source.IntegerLiteral value ->
        let judgement : Source.integer Source.typing_judgement = Source.IntegerConstrained [
          (Source.IntegerLiteral value, Source.IntegerLiteral value)
        ] in
        let* judgement = Term.lower_judgement ~supply ~env judgement in
        Ok (define Target.Integer (Target.Constant (Target.IntegerLiteral value))
          judgement definitions)
    | Source.BooleanLiteral value ->
        Ok (define Target.Boolean (Target.Constant (Target.BooleanLiteral value))
          Target.BooleanUnconstrained definitions)
    | Source.Reference (judgement, name) ->
        let* reference =
          Environment.find (Source.kind_of_typing_judgement judgement) name env
        in
        let* judgement = Term.lower_judgement ~supply ~env judgement in
        Ok (definitions, Target.AnnotatedReference { reference; judgement })
    | Source.IntegerAdd (judgement, left, right) ->
        let* definitions, left = flatten definitions left in
        let* definitions, right = flatten definitions right in
        let* judgement = Term.lower_judgement ~supply ~env judgement in
        Ok (define Target.Integer (Target.IntegerAdd (left, right)) judgement definitions)
    | Source.BooleanNot (judgement, operand) ->
        let* definitions, operand = flatten definitions operand in
        let* judgement = Term.lower_judgement ~supply ~env judgement in
        Ok (define Target.Boolean (Target.BooleanNot operand) judgement definitions)
    | Source.IntegerEqual (judgement, left, right) ->
        let* definitions, left = flatten definitions left in
        let* definitions, right = flatten definitions right in
        let* judgement = Term.lower_judgement ~supply ~env judgement in
        Ok (define Target.Boolean (Target.IntegerEqual (left, right)) judgement definitions)
    | Source.BooleanEqual (judgement, left, right) ->
        let* definitions, left = flatten definitions left in
        let* definitions, right = flatten definitions right in
        let* judgement = Term.lower_judgement ~supply ~env judgement in
        Ok (define Target.Boolean (Target.BooleanEqual (left, right)) judgement definitions)
    | Source.Conditional (judgement, condition, if_true, if_false) ->
        let* definitions, condition = flatten definitions condition in
        let* if_true = lower_annotated ~supply ~env if_true in
        let* if_false = lower_annotated ~supply ~env if_false in
        let kind = Source.kind_of_typing_judgement judgement in
        let* judgement = Term.lower_judgement ~supply ~env judgement in
        Ok (define kind (Target.Conditional (condition, if_true, if_false))
          judgement definitions)
    | Source.Arbitrary source_type ->
        let kind = Source.kind_of_source_type source_type in
        let* judgement = lower_type_judgement ~supply ~env source_type in
        let* source_type = lower_source_type ~supply ~env source_type in
        Ok (define kind (Target.Arbitrary source_type) judgement definitions)
  in
  let* definitions, reference = flatten [] expression in
  match definitions with
  | [] -> Ok (Target.Reference reference)
  | _ -> Ok (Target.Computation {
      definitions = List.rev definitions;
      yield = reference_of_expression reference;
    })

and lower_source_type : type k.
    supply:Common.supply -> env:Environment.t -> k Source.source_type ->
    (k Target.source_type, Common.error) result =
 fun ~supply ~env -> function
  | Source.IntegerUnconstrained -> Ok Target.IntegerUnconstrained
  | Source.BooleanUnconstrained -> Ok Target.BooleanUnconstrained
  | Source.IntegerConstrained ranges ->
      let rec lower_ranges = function
        | [] -> Ok []
        | (lower, upper) :: rest ->
            let* lower = lower_source_bound ~supply ~env lower in
            let* upper = lower_source_bound ~supply ~env upper in
            let* rest = lower_ranges rest in
            Ok ((lower, upper) :: rest)
      in
      let* ranges = lower_ranges ranges in
      Ok (Target.IntegerConstrained ranges)

and lower_source_bound : type k.
    supply:Common.supply -> env:Environment.t -> k Source.source_bound ->
    (k Target.source_bound, Common.error) result =
 fun ~supply ~env -> function
  | Source.Annotated expression ->
      let* expression = lower_annotated ~supply ~env expression in
      Ok (Target.Annotated expression)
  | Source.RootAnnotated (judgement, term) ->
      let* judgement = Term.lower_judgement ~supply ~env judgement in
      let* computation = Term.lower ~supply ~env term in
      Ok (Target.RootAnnotated {
        Target.judgement = judgement; Target.computation = computation;
      })
