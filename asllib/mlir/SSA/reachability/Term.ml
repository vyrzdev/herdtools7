[@@@warning "-42"]

module AST = Representation.AST

let (let*) = Result.bind

let kind_of_computation : type k. k AST.term_computation -> k AST.kind = function
  | AST.Reference reference | AST.Computation { yield = reference; _ } ->
      reference.AST.kind

let kind_of_operation : type k. k AST.term_operation -> k AST.kind = function
  | AST.Constant (AST.IntegerLiteral _) -> AST.Integer
  | AST.IntegerAdd _ -> AST.Integer
  | AST.IntegerMul _ -> AST.Integer
  | AST.Constant (AST.BooleanLiteral _) -> AST.Boolean
  | AST.BooleanNot _ -> AST.Boolean
  | AST.IntegerEqual _ -> AST.Boolean
  | AST.BooleanEqual _ -> AST.Boolean
  | AST.Conditional (_, if_true, _) -> kind_of_computation if_true

(* Interpret symbolic bounds as abstract values. Their definitions stay local
   to the bound and do not become facts about runtime expression definitions. *)
let rec analyse : type k.
    Environment.t -> k AST.term_computation -> (k Fact.t, Environment.error) result =
 fun env -> function
  | AST.Reference reference -> Environment.require env reference
  | AST.Computation { definitions; yield } ->
      let* env = List.fold_left (fun env
          (AST.Definition { id; operation } : AST.term_definition) ->
        let* env = env in
        let* fact = analyse_operation env operation in
        let reference = { AST.kind = kind_of_operation operation; id } in
        Ok (Environment.add env reference fact)) (Ok env) definitions in
      Environment.require env yield

and analyse_operation : type k.
    Environment.t -> k AST.term_operation -> (k Fact.t, Environment.error) result =
 fun env -> function
  | AST.Constant (AST.IntegerLiteral value) -> Ok (Fact.integer_exact value)
  | AST.Constant (AST.BooleanLiteral value) -> Ok (Fact.boolean value)
  | AST.IntegerAdd (left, right) ->
      let* left = Environment.require env left in
      let* right = Environment.require env right in
      Ok (Fact.integer_add left right)
  | AST.IntegerMul (left, right) ->
      let* left = Environment.require env left in
      let* right = Environment.require env right in
      Ok (Fact.integer_multiply left right)
  | AST.BooleanNot operand ->
      let* operand = Environment.require env operand in
      Ok (Fact.boolean_not operand)
  | AST.IntegerEqual (left, right) ->
      let* left = Environment.require env left in
      let* right = Environment.require env right in
      Ok (Fact.integer_equal left right)
  | AST.BooleanEqual (left, right) ->
      let* left = Environment.require env left in
      let* right = Environment.require env right in
      Ok (Fact.boolean_equal left right)
  | AST.Conditional (condition, if_true, if_false) ->
      let* condition = Environment.require env condition in
      match condition with
      | Fact.Empty -> Ok Fact.empty
      | Fact.Boolean true -> analyse env if_true
      | Fact.Boolean false -> analyse env if_false
      | Fact.Unknown ->
          let* if_true = analyse env if_true in
          let* if_false = analyse env if_false in
          Ok (Fact.join if_true if_false)
