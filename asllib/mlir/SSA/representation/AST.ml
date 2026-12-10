type identity = int

type term_unop =
  | BooleanNot

type term_binop =
  | Add
  | Mul
  | BooleanAnd

type term_operation =
  | IntegerLiteral of Z.t
  | BooleanLiteral of bool
  | Unop of term_unop * identity
  | Binop of term_binop * identity * identity
  (* Keep branch definitions here: only the selected branch is evaluated. *)
  | Conditional of identity * term_computation * term_computation
  | Reference of identity

and term_definition = {
  result : identity;
  operation : term_operation;
}

(* Definitions are ordered. Identities may name outer values or earlier results. *)
and term_computation = {
  definitions : term_definition list;
  (* Read this as xret = operation; yield xret.
     Keep literals and references directly in yield. *)
  yield : term_operation;
}

type typing_judgement =
  | IntegerConstrained of (term_computation * term_computation) list
  | IntegerUnconstrained
  | BooleanUnconstrained

(* These computations may execute inside ARBITRARY. Boolean conjunctions have
   already become conditionals; judgement terms retain BooleanAnd. *)
type unannotated_unop =
  | BooleanNot

type unannotated_binop =
  | Add
  | Mul

type unannotated_operation =
  | IntegerLiteral of Z.t
  | BooleanLiteral of bool
  | Unop of unannotated_unop * identity
  | Binop of unannotated_binop * identity * identity
  (* Keep branch definitions here: only the selected branch is evaluated. *)
  | Conditional of identity * unannotated_computation * unannotated_computation
  | Reference of identity

and unannotated_definition = {
  result : identity;
  operation : unannotated_operation;
}

and unannotated_computation = {
  definitions : unannotated_definition list;
  (* Read this as xret = operation; yield xret.
     Keep literals and references directly in yield. *)
  yield : unannotated_operation;
}

type root_annotated_computation = {
  judgement : typing_judgement;
  computation : unannotated_computation;
}

type annotated_unop =
  | BooleanNot

type annotated_binop =
  | Add of typing_judgement

type annotated_operation =
  | IntegerLiteral of Z.t
  | BooleanLiteral of bool
  | Unop of annotated_unop * identity
  | Binop of annotated_binop * identity * identity
  (* Keep branch definitions here: only the selected branch is evaluated. *)
  | Conditional of
      typing_judgement * identity * annotated_computation * annotated_computation
  | Reference of identity
  | Arbitrary of source_type

and annotated_definition = {
  result : identity;
  rhs : annotated_operation;
}

and annotated_computation = {
  definitions : annotated_definition list;
  (* Read this as xret = operation; yield xret.
     Avoid identity lookup for direct yield - i.e. literals *)
  yield : annotated_operation;
}

and source_bound =
  | Annotated of annotated_computation
  (* Symbolic normalisation can leave intermediate expressions without judgements.
     Preserve the root judgement separately; the bound is still an expression. *)
  | RootAnnotated of root_annotated_computation

(* Preserve source expression occurrences: Exact e must not become Range (e, e). *)
and source_constraint =
  | Exact of source_bound
  | Range of source_bound * source_bound

and source_type =
  (* The constraints form a union. *)
  | IntegerConstrained of source_constraint list
  | IntegerUnconstrained
  | BooleanUnconstrained

type subprogram_operation =
  | LocalDecl of identity * annotated_computation

type subprogram_block_terminator =
  | FunctionReturn of annotated_computation
  | ProcedureReturn

type subprogram_block = {
  operations: subprogram_operation list;
  terminator: subprogram_block_terminator;
}

(* Add declaration forms as we settle their representation. *)
type declaration =
  | Function of {
      name : string;
      body : subprogram_block;
    }
  | Procedure of {
      name : string;
      body : subprogram_block;
    }
