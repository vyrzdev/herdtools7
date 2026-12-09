module AST = Representation.AST

type t
type error = Missing_reference of AST.identifier

val empty : t
val add : t -> 'kind AST.reference -> 'kind Fact.t -> t
val define : t -> 'kind AST.reference -> 'kind AST.annotated_operation -> 'kind Fact.t -> t
val add_alias : t -> 'kind AST.reference -> 'kind AST.reference -> t
val refine : t -> 'kind AST.reference -> 'kind Fact.t -> t option
val same_reference : t -> 'kind AST.reference -> 'kind AST.reference -> bool
val boolean_operation : t -> AST.boolean AST.reference -> AST.boolean AST.annotated_operation option
val project : base:t -> t -> t
val join : base:t -> t -> t -> t
val find : t -> 'kind AST.reference -> 'kind Fact.t option
val require : t -> 'kind AST.reference -> ('kind Fact.t, error) result
val pp_error : Format.formatter -> error -> unit
