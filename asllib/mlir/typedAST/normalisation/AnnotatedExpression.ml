(* Constructor disambiguation is intentional; keep warning 42 nonfatal. *)
[@@@warnerror "-42"]

module Source = Asllib.AST
module Target = Representation.AST

type error = Common.error =
  | Violation of int
  | Unimplemented
  | PrecisionLoss
  | ArbitraryInAnnotation

let (let*) = Result.bind

(* Preserve source operators and convert result annotations through Judgement. *)
let normalise_expression_literal literal : (Target.annotated_expr, error) result =
  match literal with
  | Source.L_Int value ->
      (* Literals need no separate judgement; their types are intrinsic. *)
      Ok (Target.IntegerLiteral value)
  | Source.L_Bool value -> Ok (Target.BooleanLiteral value)
  | _ -> Error Unimplemented

let normalise_expression_var name : (Target.annotated_expr, error) result =
(* TODO: For now, We drop typing-judgements from references, they are of questionable value. *)
  Ok (Target.Reference name)

let normalise_expression_unop (op : Source.unop) : (Target.annotated_unop, error) result =
  match op with
  | Source.BNOT -> Ok Target.BooleanNot
  | _ -> Error Unimplemented

let normalise_expression_binop ~annotation op : (Target.annotated_binop, error) result =
  match op with
  | `BAND -> Ok Target.BooleanAnd
  | `ADD -> (
      match annotation with
      | Some ty ->
          let* judgement = Judgement.normalise ty in
          Ok (Target.Add judgement)
      | None -> Error (Violation 7) (* Expected annotation on source expression after typing. *)
    )
  | _ -> Error Unimplemented

(* Called only for compound bounds whose children have no annotations. *)
let normalise_root_annotated annotation expr =
  let* judgement = Judgement.normalise annotation in
  let* expr = UnannotatedExpression.normalise_unannotated_expression expr in
  Ok (Target.RootAnnotated { judgement; expr })

(* Source-type bounds contain expressions; ARBITRARY contains a source type.
   Keep their normalisation mutually recursive. *)
let rec normalise_integer_source_bound (expr : Source.expr) =
  match expr.Source.ty_opt with
  | Some annotation -> (
      match expr.Source.desc with
      (* A literal's type is intrinsic. Discard the retained root judgement,
         including when symbolic normalisation reduced a compound bound to it. *)
      | Source.E_Literal literal ->
          let* expr = normalise_expression_literal literal in
          Ok (Target.Annotated expr)
      (* Discard reference judgements here, as we do for other reference expressions.
         Both leaf forms use Annotated. RootAnnotated is reserved for compound
         bounds, though their operands may still be literals or references. *)
      | Source.E_Var name ->
          let* expr = normalise_expression_var name in
          Ok (Target.Annotated expr)
      | Source.E_Binop (_, left, right) -> (
          (* Symbolic normalisation rebuilds both operands without annotations,
             or returns the original expression with both annotations intact. *)
          match left.Source.ty_opt, right.Source.ty_opt with
          | Some _, Some _ ->
              let* expr = normalise_source_expression expr in
              Ok (Target.Annotated expr)
          | None, None -> normalise_root_annotated annotation expr
          | Some _, None | None, Some _ -> Error (Violation 12)
        )
      | Source.E_Cond (condition, if_true, if_false) -> (
          match condition.Source.ty_opt, if_true.Source.ty_opt, if_false.Source.ty_opt with
          | Some _, Some _, Some _ ->
              let* expr = normalise_source_expression expr in
              Ok (Target.Annotated expr)
          | None, None, None -> normalise_root_annotated annotation expr
          | _ -> Error (Violation 14) (* Expected annotations on all three children or none. *)
        )
      | _ -> Error Unimplemented
    )
  | None -> Error (Violation 11) (* Expected the checked source bound's root annotation. *)

and normalise_integer_source_constraint = function
  | Source.Constraint_Exact expr ->
      let* expr = normalise_integer_source_bound expr in
      Ok (Target.Exact expr)
  | Source.Constraint_Range (lower, upper) ->
      let* lower = normalise_integer_source_bound lower in
      let* upper = normalise_integer_source_bound upper in
      Ok (Target.Range (lower, upper))

and normalise_integer_source_constraints = function
  | [] -> Ok []
  | constraint_ :: rest ->
      let* constraint_ = normalise_integer_source_constraint constraint_ in
      let* rest = normalise_integer_source_constraints rest in
      Ok (constraint_ :: rest)

and normalise_source_type (ty : Source.ty) : (Target.source_type, error) result =
  match ty.Source.desc with
  | Source.T_Bool -> Ok Target.BooleanUnconstrained
  | Source.T_Int constraint_kind -> (
      match constraint_kind with
      | Source.UnConstrained -> Ok Target.IntegerUnconstrained
      | Source.WellConstrained (constraints, precision) -> (
          match precision with
          | Source.Precision_Full ->
              let* constraints = normalise_integer_source_constraints constraints in
              Ok (Target.IntegerConstrained constraints)
          | Source.Precision_Lost _ -> Error PrecisionLoss
        )
      | Source.PendingConstrained -> Error (Violation 6)
      | Source.Parameterized _ -> Error Unimplemented
    )
  | _ -> Error Unimplemented

and normalise_source_expression (expr : Source.expr) : (Target.annotated_expr, error) result =
  match expr.Source.desc with
  | Source.E_Literal literal -> normalise_expression_literal literal
  | Source.E_Var name -> normalise_expression_var name
  | Source.E_Unop (op, operand) ->
      let* op = normalise_expression_unop op in
      let* operand = normalise_source_expression operand in
      Ok (Target.Unop (op, operand))
  | Source.E_Binop (op, left, right) ->
      let* op = normalise_expression_binop ~annotation:expr.Source.ty_opt op in
      let* left = normalise_source_expression left in
      let* right = normalise_source_expression right in
      Ok (Target.Binop (op, left, right))
  | Source.E_Cond (condition, if_true, if_false) -> (
      match expr.Source.ty_opt with
      | Some annotation ->
          let* judgement = Judgement.normalise annotation in
          let* condition = normalise_source_expression condition in
          let* if_true = normalise_source_expression if_true in
          let* if_false = normalise_source_expression if_false in
          Ok (Target.Conditional (judgement, condition, if_true, if_false))
      | None -> Error (Violation 13) (* Expected the conditional's result annotation after typing. *)
    )
  | Source.E_Arbitrary ty ->
      let* ty = normalise_source_type ty in
      Ok (Target.Arbitrary ty)
  | _ -> Error Unimplemented
