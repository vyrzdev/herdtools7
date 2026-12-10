(* Make annotation presence explicit. Keep operators generic. *)

(* TODO: Constructor names overlap; some uses need explicit types
   to disambiguate them. *)

(* Judgement bounds contain unannotated terms.
   Giving a reference N its full singleton judgement integer {N} would
   introduce another N requiring the same judgement. *)
(* TODO: Revisit operation disambiguation if a consumer needs it.
   Expressions expose types through their judgements; terms have no annotations
   to base disambiguation on. Its necessity has not been shown for either. *)
type term_unop =
  | BooleanNot

type term_binop =
  | Add
  (* Symbolic normalisation can turn n+n into 2*n. *)
  | Mul
  | BooleanAnd

type term =
  | IntegerLiteral of Z.t
  | BooleanLiteral of bool
  | Unop of term_unop * term
  | Binop of term_binop * term * term
  | Conditional of term * term * term
  | Reference of string

type typing_judgement =
   (* Each pair is an inclusive (lower, upper) range; the list is their union.
      These judgements are not evaluated in the resulting program - they can safely be normalised.
      A singleton x can therefore become (x, x), giving analyses one range form. *)
 | IntegerConstrained of (term * term) list
 | IntegerUnconstrained
 | BooleanUnconstrained

(* These expressions come from symbolic normalisation of source bounds and may
   execute inside ARBITRARY. Terms come from typing judgements and describe values.
   Keep the languages distinct so each can be restricted to its producer's output.
   Evaluated short-circuit expressions will acquire explicit control flow before
   SSA lowering; judgement terms can retain logical operators. *)
type unannotated_unop =
  | BooleanNot

type unannotated_binop =
  | Add
  | Mul
  | BooleanAnd

type unannotated_expr =
  | IntegerLiteral of Z.t
  | BooleanLiteral of bool
  | Unop of unannotated_unop * unannotated_expr
  | Binop of unannotated_binop * unannotated_expr * unannotated_expr
  | Conditional of unannotated_expr * unannotated_expr * unannotated_expr
  | Reference of string

type root_annotated_expr = {
  judgement : typing_judgement;
  expr : unannotated_expr;
}

type annotated_unop =
  | BooleanNot (* The result type is always Boolean; no separate judgement is needed. *)

type annotated_binop =
  | Add of typing_judgement
  | BooleanAnd (* The result type is always Boolean; no separate judgement is needed. *)

(* Typing establishes operand validity. Preserve source operators and attach
   the converted result judgement. *)
type annotated_expr =
  | IntegerLiteral of Z.t (* Literals need no separate judgement; their types are intrinsic. *)
  | BooleanLiteral of bool
  | Unop of annotated_unop * annotated_expr
  | Binop of annotated_binop * annotated_expr * annotated_expr
  | Conditional of
      typing_judgement * annotated_expr * annotated_expr * annotated_expr
  | Reference of string (* TODO: For now, We drop typing-judgements from references, they are of questionable value. *)
  | Arbitrary of source_type

(* Symbolic normalisation handles our literal/reference/ADD bounds. It copies
   the original type annotation onto the new root, leaving its operands unannotated.
   However, it would leave some expressions, e.g. n MOD 2, unchanged,
   including their operand annotations.
   Implement Annotated now for such bounds when we support them. *)
and source_bound =
  | Annotated of annotated_expr
  | RootAnnotated of root_annotated_expr

(* An ARBITRARY initialiser may evaluate these bounds. Keep {e} distinct
   from {e..e}: the first contains one evaluation of e, the second two. *)
and source_constraint =
  | Exact of source_bound
  | Range of source_bound * source_bound

(* TODO: Working name! *)
and source_type =
   (* The constraints form a union. *)
 | IntegerConstrained of source_constraint list
 | IntegerUnconstrained
 | BooleanUnconstrained

type assignment_target =
  | Variable of string (* TODO: For now, We drop typing-judgements from assignment targets, they are of questionable value. *)

(* TODO: Use a limited GADT to restrict return vs Procedure return?*)
type statement =
  | Pass
  | Sequence of statement * statement
  (* TODO: For now, We drop declared types from declarations! they are of questionable value. *)
  (* Typing has established that the values admitted by the initialisers typing_judgement \subseteq the values admitted by a declared type (if present) *)
  | ImmutableDeclaration of {
      name : string;
      initialiser : annotated_expr;
    }
  | MutableDeclaration of {
      name : string;
      initialiser : annotated_expr;
    }
  | FunctionReturn of annotated_expr
  | MutableAssignment of {
    target: assignment_target;
    rhs: annotated_expr;
  }
  | ProcedureReturn

type declaration =
  | Function of {
      name : string;
      (* TODO: For now, we drop declared return typed from functions! They are of questionable value! *)
      (* Typing has established that the set of possible returned values \subseteq the set of values permitted by the declared return type. *)
      body : statement;
    }
  | Procedure of {
      name : string;
      body : statement;
    }
