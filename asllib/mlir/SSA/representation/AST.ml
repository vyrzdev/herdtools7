type integer = Typed_ast.Representation.AST.integer
type boolean = Typed_ast.Representation.AST.boolean

type 'kind kind = 'kind Typed_ast.Representation.AST.kind =
  | Integer : integer kind
  | Boolean : boolean kind

type identifier = Z.t

type _ literal =
  | IntegerLiteral : Z.t -> integer literal
  | BooleanLiteral : bool -> boolean literal

(* The witness checks local uses; agreement with the named definition still
   needs to be checked when resolving references. *)
type 'kind reference = {
  kind: 'kind kind;
  id: identifier;
}

(* A join shape records the ordered kinds, not the identities of its values. *)
type _ references =
  | Nil : unit references
  | Cons : 'kind reference * 'rest references -> ('kind * 'rest) references

(* Subprogram bodies return; only nested body regions can yield. *)
type no_yield = |

(* TODO: check against MLIR needs *)
type _ term_operation =
  | Constant : 'kind literal -> 'kind term_operation
  | IntegerAdd : integer reference * integer reference -> integer term_operation
  | IntegerMul : integer reference * integer reference -> integer term_operation
  | BooleanNot : boolean reference -> boolean term_operation
  | IntegerEqual : integer reference * integer reference -> boolean term_operation
  | BooleanEqual : boolean reference * boolean reference -> boolean term_operation
  (* Keep branch definitions inside the branch that selects them. *)
  | Conditional : boolean reference * 'kind term_computation * 'kind term_computation -> 'kind term_operation

and term_definition =
  | Definition : {
      id: identifier;
      operation: 'kind term_operation;
    } -> term_definition

and 'kind term_computation =
  | Reference of 'kind reference
  | Computation of {
      definitions: term_definition list;
      (* Yield a local definition; use Reference for a bare reference. *)
      yield: 'kind reference;
    }

type _ typing_judgement =
  | IntegerConstrained :
      (integer term_computation * integer term_computation) list -> integer typing_judgement
  | IntegerUnconstrained : integer typing_judgement
  | BooleanUnconstrained : boolean typing_judgement

type 'kind root_annotated_computation = {
  judgement: 'kind typing_judgement;
  computation: 'kind term_computation;
}

type 'kind expression_reference =
  | UnannotatedReference of 'kind reference
  (* Preserve the source occurrence's judgement without defining an alias. *)
  | AnnotatedReference of {
      reference: 'kind reference;
      judgement: 'kind typing_judgement;
    }

type _ annotated_operation =
  | Constant : 'kind literal -> 'kind annotated_operation
  | IntegerAdd : integer expression_reference * integer expression_reference -> integer annotated_operation
  | BooleanNot : boolean expression_reference -> boolean annotated_operation
  | IntegerEqual : integer expression_reference * integer expression_reference -> boolean annotated_operation
  | BooleanEqual : boolean expression_reference * boolean expression_reference -> boolean annotated_operation
  | Conditional : boolean expression_reference * 'kind annotated_computation * 'kind annotated_computation -> 'kind annotated_operation
  | Arbitrary : 'kind source_type -> 'kind annotated_operation

and annotated_definition =
  | Definition : {
      id: identifier;
      operation: 'kind annotated_operation;
      judgement: 'kind typing_judgement;
    } -> annotated_definition

and 'kind annotated_computation =
  | Reference of 'kind expression_reference
  | Computation of {
      definitions: annotated_definition list;
      yield: 'kind reference;
    }

(* Bodies use annotated_computation directly. RootAnnotated preserves source
   bounds whose intermediate annotations were lost during normalisation. *)
and 'kind source_bound =
  | RootAnnotated of 'kind root_annotated_computation
  | Annotated of 'kind annotated_computation

and _ source_type =
  | IntegerConstrained :
      (integer source_bound * integer source_bound) list -> integer source_type
  | IntegerUnconstrained : integer source_type
  | BooleanUnconstrained : boolean source_type

type 'kind local_decl = {
  result : 'kind reference;
  value : 'kind annotated_computation;
}

type 'kind source_decl = {
  name : string;
  source_type : 'kind source_type option;
  result : 'kind reference;
  value : 'kind annotated_computation;
}

type procedure_return = Typed_ast.Representation.AST.procedure_return

type ('return_kind, 'yield_shape) body = {
  statements : 'return_kind body_statement list;
  exit : ('return_kind, 'yield_shape) body_exit;
}

and _ body_statement =
  | LocalDecl : 'value_kind local_decl -> 'return_kind body_statement
  | SourceDecl : 'value_kind source_decl -> 'return_kind body_statement
  | Conditional : {
      condition : boolean annotated_computation;
      results : 'join_shape references;
      if_true : ('return_kind, 'join_shape) body;
      if_false : ('return_kind, 'join_shape) body;
    } -> 'return_kind body_statement
  | While : {
      initial_values : 'carried_shape references;
      parameters : 'carried_shape references;
      results : 'carried_shape references;
      (* Evaluate once in the outer scope, before the first condition. *)
      limit : integer source_bound option;
      (* Evaluate at the header on every iteration, including the final test. *)
      condition : boolean annotated_computation;
      (* Yields feed the parameters again. A false condition forwards the
         current parameters to the results. *)
      body : ('return_kind, 'carried_shape) body;
    } -> 'return_kind body_statement

and (_, _) body_exit =
  | Return : 'kind annotated_computation -> ('kind, 'yield_shape) body_exit
  | ProcedureReturn : (procedure_return, 'yield_shape) body_exit
  | Yield : 'yield_shape references -> ('return_kind, 'yield_shape) body_exit
  (* Both branches returning leaves no continuation in the enclosing body. *)
  | Unreachable : ('return_kind, 'yield_shape) body_exit

type declaration =
  | Function : {
      name : string;
      return_type : 'kind source_type;
      body : ('kind, no_yield) body;
    } -> declaration
  | Procedure : {
      name : string;
      body : (procedure_return, no_yield) body;
    } -> declaration
