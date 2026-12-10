(* Constructor disambiguation is intentional; keep warning 42 nonfatal. *)
[@@@warnerror "-42"]

module Source = Asllib.AST
module Target = Representation.AST

type error = Common.error

let (let*) = Result.bind

let normalise_unannotated_literal literal : (Target.unannotated_expr, error) result =
  match literal with
  | Source.L_Int value -> Ok (Target.IntegerLiteral value)
  | Source.L_Bool value -> Ok (Target.BooleanLiteral value)
  | _ -> Error Common.Unimplemented

let normalise_unannotated_unop (op : Source.unop) : (Target.unannotated_unop, error) result =
  match op with
  | Source.BNOT -> Ok Target.BooleanNot
  | _ -> Error Common.Unimplemented

let normalise_unannotated_binop op : (Target.unannotated_binop, error) result =
  match op with
  | `ADD -> Ok Target.Add
  | `MUL -> Ok Target.Mul
  | `BAND -> Ok Target.BooleanAnd
  | _ -> Error Common.Unimplemented

let rec normalise_unannotated_expression (expr : Source.expr) :
    (Target.unannotated_expr, error) result =
  match expr.Source.desc with
  | Source.E_Literal literal -> normalise_unannotated_literal literal
  | Source.E_Var name -> Ok (Target.Reference name)
  | Source.E_Unop (op, operand) ->
      let* op = normalise_unannotated_unop op in
      let* operand = normalise_unannotated_expression operand in
      Ok (Target.Unop (op, operand))
  | Source.E_Binop (op, left, right) ->
      let* op = normalise_unannotated_binop op in
      let* left = normalise_unannotated_expression left in
      let* right = normalise_unannotated_expression right in
      Ok (Target.Binop (op, left, right))
  | Source.E_Cond (condition, if_true, if_false) ->
      let* condition = normalise_unannotated_expression condition in
      let* if_true = normalise_unannotated_expression if_true in
      let* if_false = normalise_unannotated_expression if_false in
      Ok (Target.Conditional (condition, if_true, if_false))
  | Source.E_Arbitrary _ -> Error Common.ArbitraryInAnnotation
  | _ -> Error Common.Unimplemented
