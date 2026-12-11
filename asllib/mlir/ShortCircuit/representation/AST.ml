(* Evaluated expressions express short-circuit evaluation through Conditional.
   Ordinary SSA binops receive already computed operands. Keep the RHS inside
   a conditional before SSA lowering introduces its definitions.
   Keep the full form distinct from TypedAST; shared structure can be factored later. *)

(* Terms describe typing judgements and are not executed in the resulting program.
   Their logical operators need not become conditional control flow. *)
type term_unop =
  | BooleanNot

type term_binop =
  | Add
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
     Judgement singletons can use equal endpoints because they are not evaluated. *)
  | IntegerConstrained of (term * term) list
  | IntegerUnconstrained
  | BooleanUnconstrained

(* These expressions come from symbolically normalised source bounds and may
   execute inside ARBITRARY. Short-circuit evaluation is explicit here, just as
   in annotated expressions; their permitted forms remain distinct from terms. *)
type unannotated_unop =
  | BooleanNot

type unannotated_binop =
  | Add
  | Mul

type unannotated_expr =
  | IntegerLiteral of Z.t
  | BooleanLiteral of bool
  | Unop of unannotated_unop * unannotated_expr
  | Binop of unannotated_binop * unannotated_expr * unannotated_expr
  | Conditional of unannotated_expr * unannotated_expr * unannotated_expr
  | Reference of string

(* TypedAST normalisation reserves this for compound bounds. Literals and references
   can be operands, but a leaf bound uses Annotated. Short-circuit lowering keeps
   compound roots compound. *)
type root_annotated_expr = {
  judgement : typing_judgement;
  expr : unannotated_expr;
}

type annotated_unop =
  | BooleanNot (* The result type is intrinsic; no separate judgement is needed. *)

type annotated_binop =
  | Add of typing_judgement

type annotated_expr =
  | IntegerLiteral of Z.t
  | BooleanLiteral of bool
  | Unop of annotated_unop * annotated_expr
  | Binop of annotated_binop * annotated_expr * annotated_expr
  | Conditional of
      typing_judgement * annotated_expr * annotated_expr * annotated_expr
  | Reference of string
  | Arbitrary of source_type

and source_bound =
  | Annotated of annotated_expr
  | RootAnnotated of root_annotated_expr

(* ARBITRARY may evaluate these bounds. Exact e contains one evaluation;
   Range (e, e) contains two. *)
and source_constraint =
  | Exact of source_bound
  | Range of source_bound * source_bound

and source_type =
  (* The constraints form a union. *)
  | IntegerConstrained of source_constraint list
  | IntegerUnconstrained
  | BooleanUnconstrained

type assignment_target =
  | Variable of string

type statement =
  | Pass
  | Sequence of statement * statement
  | Conditional of {
      condition : annotated_expr;
      if_true : statement;
      if_false : statement;
    }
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
      target : assignment_target;
      rhs : annotated_expr;
    }
  | ProcedureReturn

type declaration =
  | Function of {
      name : string;
      body : statement;
    }
  | Procedure of {
      name : string;
      body : statement;
    }
