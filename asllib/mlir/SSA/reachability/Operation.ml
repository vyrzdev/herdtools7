[@@@warning "-42"]

module AST = Representation.AST

let (let*) = Result.bind

let reference_of_expression = function
  | AST.UnannotatedReference reference
  | AST.AnnotatedReference { reference; _ } -> reference

let result_reference : type k. k AST.annotated_computation -> k AST.reference = function
  | AST.Reference reference -> reference_of_expression reference
  | AST.Computation { yield; _ } -> yield

let analyse_reference : type k.
    Environment.t -> k AST.expression_reference -> (k Fact.t, Environment.error) result =
 fun env -> function
  | AST.UnannotatedReference reference -> Environment.require env reference
  | AST.AnnotatedReference { reference; judgement } ->
      let* baseline = Judgement.analyse env judgement in
      match Environment.find env reference with
      | None -> Ok baseline
      | Some fact -> Ok (Fact.intersect baseline fact)

let refine_reference env reference fact =
  Environment.refine env (reference_of_expression reference) fact

(* Refinement follows Boolean definitions and declaration aliases. It records
   unary facts, not relations: x != y only narrows x when y is a singleton. *)
let rec assume_boolean env reference expected =
  let* fact = analyse_reference env reference in
  let fact = Fact.intersect fact (Fact.boolean expected) in
  match refine_reference env reference fact with
  | None -> Ok None
  | Some env ->
      match Environment.boolean_operation env (reference_of_expression reference) with
      | Some (AST.BooleanNot operand) -> assume_boolean env operand (not expected)
      | Some (AST.IntegerEqual (left, right)) ->
          assume_integer_equal env left right expected
      | Some (AST.BooleanEqual (left, right)) ->
          assume_boolean_equal env left right expected
      | Some (AST.Constant _ | AST.Conditional _ | AST.Arbitrary _) | None -> Ok (Some env)

and assume_integer_equal env left right expected =
  let* left_fact = analyse_reference env left in
  let* right_fact = analyse_reference env right in
  if Environment.same_reference env (reference_of_expression left) (reference_of_expression right) then
    Ok (if expected then Some env else None)
  else
    let left_fact, right_fact =
      if expected then
        let shared = Fact.intersect left_fact right_fact in shared, shared
      else
        let exclude other fact = match Fact.integer_singleton other with
          | None -> fact | Some value -> Fact.integer_remove value fact in
        exclude right_fact left_fact, exclude left_fact right_fact
    in
    match refine_reference env left left_fact with
    | None -> Ok None
    | Some env -> Ok (refine_reference env right right_fact)

and assume_boolean_equal env left right expected =
  let* left_fact = analyse_reference env left in
  let* right_fact = analyse_reference env right in
  if Environment.same_reference env (reference_of_expression left) (reference_of_expression right) then
    Ok (if expected then Some env else None)
  else match left_fact, right_fact with
    | Fact.Empty, _ | _, Fact.Empty -> Ok None
    | Fact.Boolean value, _ -> assume_boolean env right (if expected then value else not value)
    | _, Fact.Boolean value -> assume_boolean env left (if expected then value else not value)
    | Fact.Unknown, Fact.Unknown -> Ok (Some env)

let split_reference env reference =
  let* if_true = assume_boolean env reference true in
  let* if_false = assume_boolean env reference false in
  Ok (if_true, if_false)

let rec analyse : type k.
    ?report:Report.t -> ?id:AST.identifier -> Environment.t -> k AST.annotated_operation ->
    (k Fact.t, Environment.error) result =
 fun ?report ?id env -> function
  | AST.Constant (AST.IntegerLiteral value) -> Ok (Fact.integer_exact value)
  | AST.Constant (AST.BooleanLiteral value) -> Ok (Fact.boolean value)
  | AST.IntegerAdd (left, right) ->
      let* left = analyse_reference env left in
      let* right = analyse_reference env right in
      Ok (Fact.integer_add left right)
  | AST.BooleanNot operand ->
      let* operand = analyse_reference env operand in
      Ok (Fact.boolean_not operand)
  | AST.IntegerEqual (left, right) ->
      let* left_fact = analyse_reference env left in
      let* right_fact = analyse_reference env right in
      Ok (if Fact.is_empty left_fact || Fact.is_empty right_fact then Fact.empty
        else if Environment.same_reference env (reference_of_expression left) (reference_of_expression right)
        then Fact.boolean true else Fact.integer_equal left_fact right_fact)
  | AST.BooleanEqual (left, right) ->
      let* left_fact = analyse_reference env left in
      let* right_fact = analyse_reference env right in
      Ok (if Fact.is_empty left_fact || Fact.is_empty right_fact then Fact.empty
        else if Environment.same_reference env (reference_of_expression left) (reference_of_expression right)
        then Fact.boolean true else Fact.boolean_equal left_fact right_fact)
  | AST.Conditional (condition, if_true, if_false) ->
      let* true_env, false_env = split_reference env condition in
      Option.iter (fun id -> Report.conditional report (Report.Expression id) true_env false_env) id;
      let branch env computation = match env with
        | None -> Ok Fact.empty
        | Some env -> analyse_computation ?report env computation in
      let* if_true = branch true_env if_true in
      let* if_false = branch false_env if_false in
      Ok (Fact.join if_true if_false)
  | AST.Arbitrary _ -> Ok Fact.unknown

and analyse_definition ?report env
    (AST.Definition { id; operation; judgement } : AST.annotated_definition) =
  let* baseline = Judgement.analyse env judgement in
  let* derived = if Fact.is_empty baseline then Ok Fact.empty
    else analyse ?report ~id env operation in
  let reference = { AST.kind = Judgement.kind judgement; id } in
  let fact = Fact.intersect baseline derived in
  Report.value report reference fact;
  Ok (Environment.define env reference operation fact, Fact.is_empty fact)

and analyse_definitions ?report env = function
  | [] -> Ok (Some env)
  | definition :: rest ->
      let* env, empty = analyse_definition ?report env definition in
      if empty then Ok None else analyse_definitions ?report env rest

and analyse_computation_with_environment : type k.
    ?report:Report.t -> Environment.t -> k AST.annotated_computation ->
    (Environment.t * k Fact.t, Environment.error) result =
 fun ?report env -> function
  | AST.Reference reference ->
      let* fact = analyse_reference env reference in Ok (env, fact)
  | AST.Computation { definitions; yield } ->
      let* local = analyse_definitions ?report env definitions in
      match local with
      | None -> Ok (env, Fact.empty)
      | Some local ->
          let* fact = Environment.require local yield in Ok (local, fact)

and analyse_computation : type k.
    ?report:Report.t -> Environment.t -> k AST.annotated_computation ->
    (k Fact.t, Environment.error) result =
 fun ?report env computation ->
  let* _, fact = analyse_computation_with_environment ?report env computation in
  Ok fact

let split_condition ?report env computation =
  let* env, fact = analyse_computation_with_environment ?report env computation in
  if Fact.is_empty fact then Ok (None, None)
  else
    let reference = match computation with
      | AST.Reference reference -> reference
      | AST.Computation { yield; _ } -> AST.UnannotatedReference yield in
    split_reference env reference
