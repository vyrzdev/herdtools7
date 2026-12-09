(* Constructor disambiguation is intentional; keep warning 42 nonfatal. *)
[@@@warnerror "-42"]

module Source = Asllib.AST
module Target = Representation.AST

type error = Common.error
type some_term = | Term : 'kind Target.term -> some_term [@@unboxed]

let (let*) = Result.bind

let kind_of_reference ~env name =
  match Environment.find_opt name env with
  | Some (Environment.Binding kind) -> Ok (Common.Kind kind)
  | None -> Error (Common.Violation 1)

let require_kind : type k other.
    k Target.kind -> other Target.term -> (k Target.term, error) result =
 fun kind term ->
  match kind, Target.kind_of_term term with
  | Target.Integer, Target.Integer -> Ok term
  | Target.Boolean, Target.Boolean -> Ok term
  | _ -> Error (Common.Violation 44)

let normalise_term_literal literal =
  match literal with
  | Source.L_Int value -> Ok(Term (Target.IntegerLiteral value : Target.integer Target.term))
  | Source.L_Bool value -> Ok(Term (Target.BooleanLiteral value : Target.boolean Target.term))
  | _ -> Error Common.Unimplemented

let rec normalise_term ~env (expr: Source.expr) =
  match expr.Source.desc with
  | Source.E_Literal literal -> normalise_term_literal literal
  | Source.E_Var name ->
    let* Common.Kind kind = kind_of_reference ~env name in
    Ok (Term (Target.Reference (kind, name) : _ Target.term))
  | Source.E_Unop (op, operand) -> normalise_term_unop ~env op operand
  | Source.E_Binop (op, left, right) -> normalise_term_binop ~env op left right
  | Source.E_Cond (condition, if_true, if_false) ->
      normalise_term_conditional ~env condition if_true if_false
  | Source.E_Arbitrary _ -> Error Common.ArbitraryInAnnotation
  | _ -> Error Common.Unimplemented

and normalise_term_conditional ~env condition if_true if_false =
  let* Term condition = normalise_term ~env condition in
  let* condition = require_kind Target.Boolean condition in
  let* Term if_true = normalise_term ~env if_true in
  let* Term if_false = normalise_term ~env if_false in
  let* if_false = require_kind (Target.kind_of_term if_true) if_false in
  Ok (Term (Target.Conditional (condition, if_true, if_false) : _ Target.term))

and normalise_term_unop ~env op operand =
  match op with
  | Source.BNOT -> normalise_term_unop_bnot ~env operand
  | _ -> Error Common.Unimplemented

and normalise_term_unop_bnot ~env operand =
  let* Term operand = normalise_term ~env operand in
  match Target.kind_of_term operand with
  | Target.Boolean ->
      Ok (Term (Target.BooleanNot operand : Target.boolean Target.term))
  | _ -> Error (Common.Violation 29)

and normalise_term_binop ~env op left right =
  match op with
  | `ADD -> normalise_term_binop_add ~env left right
  | `MUL -> normalise_term_binop_mul ~env left right
  | `EQ -> normalise_term_binop_eq ~env left right
  | _ -> Error Common.Unimplemented

and normalise_term_binop_add ~env left right =
  let* Term left = normalise_term ~env left in
  let* Term right = normalise_term ~env right in
  match Target.kind_of_term left, Target.kind_of_term right with
  (* An integer left operand requires an integer right operand. *)
  | Target.Integer, Target.Integer ->
      Ok (Term (Target.IntegerAdd (left, right) : Target.integer Target.term))
  (* Avoid enumerating all illegal forms. Once all legal forms are handled,
     change this to Violation. *)
  | _ -> Error Common.Unimplemented

and normalise_term_binop_mul ~env left right =
  let* Term left = normalise_term ~env left in
  let* Term right = normalise_term ~env right in
  match Target.kind_of_term left, Target.kind_of_term right with
  | Target.Integer, Target.Integer ->
      Ok (Term (Target.IntegerMul (left, right) : Target.integer Target.term))
  (* Avoid enumerating all illegal forms. Once all legal forms are handled,
     change this to Violation. *)
  | _ -> Error Common.Unimplemented

and normalise_term_binop_eq ~env left right =
  let* Term left = normalise_term ~env left in
  let* Term right = normalise_term ~env right in
  match Target.kind_of_term left, Target.kind_of_term right with
  | Target.Integer, Target.Integer ->
      Ok (Term (Target.IntegerEqual (left, right) : Target.boolean Target.term))
  | Target.Boolean, Target.Boolean ->
      Ok (Term (Target.BooleanEqual (left, right) : Target.boolean Target.term))
  (* Avoid enumerating all illegal forms. Once all legal forms are handled,
     change this to Violation. *)
  | _ -> Error Common.Unimplemented

let normalise_integer_constraint ~env = function
  | Source.Constraint_Exact expr -> (
    let* Term term = normalise_term ~env expr in
    match Target.kind_of_term term with
    | Target.Integer ->  Ok ((term, term) :
            Target.integer Target.term * Target.integer Target.term)
    | _ -> Error (Common.Violation 35)
  )
  | Source.Constraint_Range (lower, upper) -> (
      let* Term lower = normalise_term ~env lower in
      let* Term upper = normalise_term ~env upper in
      match (Target.kind_of_term lower, Target.kind_of_term upper) with
      | (Target.Integer, Target.Integer) -> Ok ((lower, upper) :
              Target.integer Target.term * Target.integer Target.term)
      | _ -> Error (Common.Violation 36)
  )

let rec normalise_integer_constraints ~env = function
  | [] -> Ok []
  | constraint_ :: rest ->
      let* range = normalise_integer_constraint ~env constraint_ in
      let* rest = normalise_integer_constraints ~env rest in
      Ok (range :: rest)

let normalise_integer_annotation ~env (annotation : Source.ty) :
    (Target.integer Target.typing_judgement, error) result =
  match annotation.Source.desc with
  | Source.T_Int constraint_kind -> (
    match constraint_kind with
    | Source.UnConstrained -> Ok (Target.IntegerUnconstrained)
    | Source.WellConstrained (constraints, precision) -> (
      match precision with
      | Source.Precision_Full ->
        let* constraints' = normalise_integer_constraints ~env constraints in
        Ok (Target.IntegerConstrained (constraints') : Target.integer Target.typing_judgement)

      (* TODO: For now, we defer precision lost type annotations - requires further review. *)
      | Source.Precision_Lost _ -> Error Common.PrecisionLoss
    )
    | Source.PendingConstrained -> Error (Common.Violation 2) (* Pending constraints should have been resolved by typing. *)
    | Source.Parameterized _ -> Error Common.Unimplemented
  )
  | Source.T_Named _ -> Error Common.Unimplemented
  | _ -> Error (Common.Violation 4) (* Got non-integer annotation on integer expression! *)

let normalise_boolean_annotation (annotation : Source.ty) :
    (Target.boolean Target.typing_judgement, error) result =
  match annotation.Source.desc with
  | Source.T_Bool -> Ok Target.BooleanUnconstrained
  | Source.T_Named _ -> Error Common.Unimplemented
  | _ -> Error (Common.Violation 41) (* Got non-boolean annotation on boolean expression! *)

let normalise_annotation : type k.
    env:Environment.t -> k Target.kind -> Source.ty ->
    (k Target.typing_judgement, error) result =
 fun ~env kind annotation ->
  match kind with
  | Target.Integer -> normalise_integer_annotation ~env annotation
  | Target.Boolean -> normalise_boolean_annotation annotation
