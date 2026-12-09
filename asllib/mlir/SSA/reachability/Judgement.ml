[@@@warning "-42"]

module AST = Representation.AST

let (let*) = Result.bind

let kind : type k. k AST.typing_judgement -> k AST.kind = function
  | AST.IntegerUnconstrained -> AST.Integer
  | AST.IntegerConstrained _ -> AST.Integer
  | AST.BooleanUnconstrained -> AST.Boolean

let analyse : type k.
    Environment.t -> k AST.typing_judgement -> (k Fact.t, Environment.error) result =
 fun env -> function
  | AST.IntegerUnconstrained -> Ok Fact.unknown
  | AST.BooleanUnconstrained -> Ok Fact.unknown
  | AST.IntegerConstrained ranges ->
      (* Normalise once. Repeatedly joining a growing union makes explicit
         constraints with thousands of alternatives quadratic. *)
      let* intervals, unknown = List.fold_left (fun accumulated (lower, upper) ->
        let* intervals, unknown = accumulated in
        let* lower = Term.analyse env lower in
        let* upper = Term.analyse env upper in
        match Fact.integer_range lower upper with
        | Fact.Empty -> Ok (intervals, unknown)
        | Fact.Unknown -> Ok (intervals, true)
        | Fact.Integer ranges -> Ok (List.rev_append ranges intervals, unknown))
        (Ok ([], false)) ranges in
      Ok (if unknown then Fact.unknown else Fact.integer intervals)
