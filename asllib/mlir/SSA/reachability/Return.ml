module AST = Representation.AST

type _ t =
  | Integer : AST.integer Fact.t -> AST.integer t
  | Boolean : AST.boolean Fact.t -> AST.boolean t
  | Procedure : AST.procedure_return t

let of_value : type k. k AST.kind -> k Fact.t -> k t = fun kind fact ->
  match kind with AST.Integer -> Integer fact | AST.Boolean -> Boolean fact

let join : type r. r t -> r t -> r t = fun left right ->
  match left, right with
  | Integer left, Integer right -> Integer (Fact.join left right)
  | Boolean left, Boolean right -> Boolean (Fact.join left right)
  | Procedure, Procedure -> Procedure

let join_option left right = match left, right with
  | None, value | value, None -> value
  | Some left, Some right -> Some (join left right)
