(* Constructor disambiguation is intentional; keep warning 42 nonfatal. *)
[@@@warnerror "-42"]

module Source = Asllib.AST
module Target = Representation.AST

type error = Common.error

let (let*) = Result.bind

(* Normalise term structure without resolving overloaded operators. *)
let normalise_term_literal literal : (Target.term, error) result =
  match literal with
  | Source.L_Int value -> Ok (Target.IntegerLiteral value)
  | Source.L_Bool value -> Ok (Target.BooleanLiteral value)
  | _ -> Error Common.Unimplemented

let normalise_term_unop (op : Source.unop) : (Target.term_unop, error) result =
  match op with
  | Source.BNOT -> Ok Target.BooleanNot
  | _ -> Error Common.Unimplemented

let normalise_term_binop op : (Target.term_binop, error) result =
  match op with
  | `ADD -> Ok Target.Add
  | `MUL -> Ok Target.Mul
  | `BAND -> Ok Target.BooleanAnd
  | _ -> Error Common.Unimplemented

let rec normalise_term (expr : Source.expr) : (Target.term, error) result =
  match expr.Source.desc with
  | Source.E_Literal literal -> normalise_term_literal literal
  | Source.E_Var name -> Ok (Target.Reference name)
  | Source.E_Unop (op, operand) ->
      let* op = normalise_term_unop op in
      let* operand = normalise_term operand in
      Ok (Target.Unop (op, operand))
  | Source.E_Binop (op, left, right) ->
      let* op = normalise_term_binop op in
      let* left = normalise_term left in
      let* right = normalise_term right in
      Ok (Target.Binop (op, left, right))
  | Source.E_Cond (condition, if_true, if_false) ->
      let* condition = normalise_term condition in
      let* if_true = normalise_term if_true in
      let* if_false = normalise_term if_false in
      Ok (Target.Conditional (condition, if_true, if_false))
  | Source.E_Arbitrary _ -> Error Common.ArbitraryInAnnotation
  | _ -> Error Common.Unimplemented
