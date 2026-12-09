type integer = Integer_kind
type boolean = Boolean_kind

type _ kind =
  | Integer : integer kind
  | Boolean : boolean kind

(* TODO: Constructor names overlap; some uses need explicit types
   to disambiguate them. *)

(* Terms retain their kind but carry no further typing annotations.
   Giving a reference N its full singleton judgement integer {N} would
   introduce another N requiring the same judgement. *)
type 'kind term =
  | IntegerLiteral : Z.t -> integer term
  | BooleanLiteral : bool -> boolean term
  | IntegerAdd : integer term * integer term -> integer term
  (* Symbolic normalisation can turn n+n into 2*n. *)
  | IntegerMul : integer term * integer term -> integer term
  | BooleanNot : boolean term -> boolean term
  | IntegerEqual : integer term * integer term -> boolean term
  | BooleanEqual : boolean term * boolean term -> boolean term
  | Conditional : boolean term * 'kind term * 'kind term -> 'kind term
  (* Carry a kind value so consumers can match on it when the index is abstract.
     The Reference constructor alone does not determine the kind. *)
  | Reference : 'kind kind * string -> 'kind term

let rec kind_of_term : type k. k term -> k kind = function
  | IntegerLiteral _ -> Integer
  | BooleanLiteral _ -> Boolean
  | IntegerAdd _ -> Integer
  | IntegerMul _ -> Integer
  | BooleanNot _ -> Boolean
  | IntegerEqual _ -> Boolean
  | BooleanEqual _ -> Boolean
  (* A chain of conditionals can make repeated kind checks quadratic.
     TODO: Consider the value of expression kinding. *)
  | Conditional (_, if_true, _) -> kind_of_term if_true
  | Reference (kind, _) -> kind

type 'kind typing_judgement =
   (* Each pair is an inclusive (lower, upper) range; the list is their union.
      For simplicity, a singleton x is normalised to (x, x). *)
 | IntegerConstrained : (integer term * integer term) list -> integer typing_judgement
 | IntegerUnconstrained : integer typing_judgement
 | BooleanUnconstrained : boolean typing_judgement

let kind_of_typing_judgement : type k. k typing_judgement -> k kind = function
  | IntegerConstrained _ -> Integer
  | IntegerUnconstrained -> Integer
  | BooleanUnconstrained -> Boolean

type 'kind annotated_expr =
  (* Literals: *)
  | IntegerLiteral : Z.t -> integer annotated_expr (* Literals need no separate typing judgement here - their types are intrinsic! *)
  | BooleanLiteral : bool -> boolean annotated_expr
  (* Integer Producing Operations:*)
  (* - Binary Operations: *)
  | IntegerAdd : integer typing_judgement * integer annotated_expr * integer annotated_expr -> integer annotated_expr
  (* Boolean Producing Operations: *)
  (* - Unary Operations: *)
  | BooleanNot : boolean typing_judgement * boolean annotated_expr -> boolean annotated_expr
  (* - Equality Operations:*)
  | IntegerEqual : boolean typing_judgement * integer annotated_expr * integer annotated_expr -> boolean annotated_expr
  | BooleanEqual : boolean typing_judgement * boolean annotated_expr * boolean annotated_expr -> boolean annotated_expr
  (* Conditionals: *)
  | Conditional : 'kind typing_judgement * boolean annotated_expr * 'kind annotated_expr * 'kind annotated_expr -> 'kind annotated_expr
  | Reference : 'kind typing_judgement * string -> 'kind annotated_expr
  | Arbitrary : 'kind source_type -> 'kind annotated_expr

(* Symbolic normalisation can rebuild a bound with only its root annotation.
   It leaves some expressions, e.g. conditionals, unchanged, including their
   operand annotations. *)
and 'kind source_bound =
  | Annotated of 'kind annotated_expr
  | RootAnnotated of 'kind typing_judgement * 'kind term

(* TODO: Working name! *)
and 'kind source_type =
   (* Each pair is an inclusive (lower, upper) range; the list is their union.
      For simplicity, a singleton x is normalised to (x, x). *)
 | IntegerConstrained : (integer source_bound * integer source_bound) list -> integer source_type
 | IntegerUnconstrained : integer source_type
 | BooleanUnconstrained : boolean source_type

let kind_of_source_type : type k. k source_type -> k kind = function
  | IntegerConstrained _ -> Integer
  | IntegerUnconstrained -> Integer
  | BooleanUnconstrained -> Boolean

let kind_of_expression : type k. k annotated_expr -> k kind = function
  | IntegerLiteral _ -> Integer
  | BooleanLiteral _ -> Boolean
  | IntegerAdd _ -> Integer
  | BooleanNot _ -> Boolean
  | IntegerEqual _ -> Boolean
  | BooleanEqual _ -> Boolean
  | Conditional (judgement, _, _, _) -> kind_of_typing_judgement judgement
  | Reference (judgement, _) -> kind_of_typing_judgement judgement
  | Arbitrary ty -> kind_of_source_type ty

type procedure_return = Procedure_return

(* The statement index describes the enclosing subprogram's return kind.
   Sharing the index with the function's return type checks the kind of
   returned values, not whether they satisfy its constraints or whether
   a return occurs on every path. *)
type 'kind statement =
  | Pass : 'kind statement
  | Sequence : 'kind statement * 'kind statement -> 'kind statement
  | Conditional : boolean annotated_expr * 'kind statement * 'kind statement -> 'kind statement
  (* Evaluate the limit once, before the first condition, even for zero iterations. *)
  | While : {
      condition : boolean annotated_expr;
      limit : integer source_bound option;
      body : 'kind statement;
    } -> 'kind statement
  (* The declaration's value kind is existential, independent of the return kind.
     Its optional source type and initialiser share that kind. *)
  | ImmutableDeclaration : {
      name : string;
      source_type : 'value_kind source_type option;
      initialiser : 'value_kind annotated_expr;
    } -> 'kind statement
  | MutableDeclaration : {
      name : string;
      source_type : 'value_kind source_type option;
      initialiser : 'value_kind annotated_expr;
    } -> 'kind statement
  | Assignment : {
      name : string;
      judgement : 'value_kind typing_judgement;
      value : 'value_kind annotated_expr;
    } -> 'kind statement
  | Return : 'kind annotated_expr -> 'kind statement
  | ProcedureReturn : procedure_return statement

type declaration =
  | Function : {
      name : string;
      return_type : 'kind source_type;
      body : 'kind statement;
    } -> declaration
  | Procedure : {
      name : string;
      body : procedure_return statement;
    } -> declaration
