(* Keep executable identities and term-local identities distinct without boxing them. *)
type source_identity = SourceIdentity of int [@@unboxed]
type term_identity = TermIdentity of int [@@unboxed]

type term_unop =
  | BooleanNot

type term_binop =
  | Add
  | Mul
  | BooleanAnd

type term_operation =
  | IntegerLiteral of Z.t
  | BooleanLiteral of bool
  | Unop of term_unop * term_identity
  | Binop of term_binop * term_identity * term_identity
  (* Keep branch definitions here: only the selected branch is evaluated. *)
  | Conditional of term_identity * term_computation * term_computation
  (* Term operands accept only term_identity. Import an executable value into
     that namespace here; executable computations already share source_identity
     with their enclosing body and need no such import.
     TODO: Compare explicit imports with local/source identity variants on operands
     against a real term consumer. *)
  | SourceReference of source_identity

and term_definition = {
  result : term_identity;
  operation : term_operation;
}

(* Definitions are ordered within this term's namespace. Only SourceReference
   can refer to the surrounding executable program. *)
and term_computation = {
  definitions : term_definition list;
  (* Read this as xret = operation; yield xret.
     Keep literals and source references directly in yield. *)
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
  | Unop of unannotated_unop * source_identity
  | Binop of unannotated_binop * source_identity * source_identity
  (* A branch can return an existing identity without computing a new value. *)
  | Conditional of source_identity * unannotated_branch * unannotated_branch

and unannotated_definition = {
  result : source_identity;
  operation : unannotated_operation;
}

and unannotated_computation = {
  definitions : unannotated_definition list;
  (* Read this as xret = operation; yield xret.
     Keep literals directly in yield. Reference-only branches use Reference. *)
  yield : unannotated_operation;
}

(* Used only for conditional branches inside the unannotated language. *)
and unannotated_branch =
  | Reference of source_identity
  | UnannotatedComputation of unannotated_computation

(* Normalisation reserves root annotations for compound bounds. Rely on that
   invariant; the contained computation language remains general. *)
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
  | Unop of annotated_unop * source_identity
  | Binop of annotated_binop * source_identity * source_identity
  (* Reuse body atoms for branch results: these computations share their enclosing
     namespace, so returning an existing identity needs no reference operation.
     Keep computed branch definitions here; only the selected branch is evaluated. *)
  | Conditional of
      typing_judgement * source_identity * atom * atom
  | Arbitrary of source_type

and annotated_definition = {
  result : source_identity;
  rhs : annotated_operation;
}

and annotated_computation = {
  definitions : annotated_definition list;
  (* Read this as xret = operation; yield xret.
     Keep literals directly in yield. Existing values use the outer Reference case. *)
  yield : annotated_operation;
}

(* Body values, also reused as conditional branch results. Operands inside a
   computation already name identities directly; they do not need this wrapper. *)
and atom =
  | Reference of source_identity
  | AnnotatedComputation of annotated_computation

and source_bound =
  (* References carry no occurrence judgement, just as in ordinary atoms. *)
  | Reference of source_identity
  | AnnotatedComputation of annotated_computation
  (* Symbolic normalisation can leave intermediate expressions without judgements.
     Preserve the root judgement separately; the bound is still an expression. *)
  | RootAnnotatedComputation of root_annotated_computation
[@@warning "-30"] (* These alternatives deliberately share names with atom. *)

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
  | LocalDecl of source_identity * atom
  | Conditional of {
      (* Continuing branches yield values in this order. Returning branches
         supply no values and leave the enclosing subprogram directly. *)
      results : source_identity list;
      condition : atom;
      if_true : subprogram_region;
      if_false : subprogram_region;
    }

and subprogram_region_terminator =
  | FunctionReturn of atom
  | ProcedureReturn
  | Yield of source_identity list
  (* The preceding conditional has no continuing branch. *)
  | Unreachable

(* TODO: Consider using a GADT to restrict the permitted terminators of each region. *)
and subprogram_region = {
  operations: subprogram_operation list;
  terminator: subprogram_region_terminator;
}

(* Add declaration forms as we settle their representation. *)
type declaration =
  | Function of {
      name : string;
      body : subprogram_region;
    }
  | Procedure of {
      name : string;
      body : subprogram_region;
    }
