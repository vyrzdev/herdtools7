module AST = Representation.AST

type interval = Z.t * Z.t

type _ t = private
  | Empty : 'kind t
  | Unknown : 'kind t
  | Integer : interval list -> AST.integer t
  | Boolean : bool -> AST.boolean t

val empty : 'kind t
val unknown : 'kind t
val integer : interval list -> AST.integer t
val integer_exact : Z.t -> AST.integer t
val boolean : bool -> AST.boolean t
val is_empty : 'kind t -> bool
val integer_singleton : AST.integer t -> Z.t option
val integer_remove : Z.t -> AST.integer t -> AST.integer t
val join : 'kind t -> 'kind t -> 'kind t
val intersect : 'kind t -> 'kind t -> 'kind t

val integer_add : AST.integer t -> AST.integer t -> AST.integer t
val integer_multiply : AST.integer t -> AST.integer t -> AST.integer t
val integer_range : AST.integer t -> AST.integer t -> AST.integer t
val integer_equal : AST.integer t -> AST.integer t -> AST.boolean t
val boolean_not : AST.boolean t -> AST.boolean t
val boolean_equal : AST.boolean t -> AST.boolean t -> AST.boolean t
val pp : Format.formatter -> 'kind t -> unit
