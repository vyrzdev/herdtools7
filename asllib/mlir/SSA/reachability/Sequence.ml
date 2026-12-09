module AST = Representation.AST

type _ t =
  | Nil : unit t
  | Cons : 'kind Fact.t * 'rest t -> ('kind * 'rest) t

let (let*) = Result.bind

let rec analyse : type s. Environment.t -> s AST.references -> (s t, Environment.error) result =
 fun env -> function
  | AST.Nil -> Ok Nil
  | AST.Cons (reference, rest) ->
      let* fact = Environment.require env reference in
      let* rest = analyse env rest in
      Ok (Cons (fact, rest))

let rec is_empty : type s. s t -> bool = function
  | Nil -> false
  | Cons (fact, rest) -> Fact.is_empty fact || is_empty rest

let rec join : type s. s t -> s t -> s t = fun left right ->
  match left, right with
  | Nil, Nil -> Nil
  | Cons (left, left_rest), Cons (right, right_rest) ->
      Cons (Fact.join left right, join left_rest right_rest)

let rec bind : type s. ?report:Report.t -> Environment.t -> s AST.references -> s t -> Environment.t =
 fun ?report env references facts ->
  match references, facts with
  | AST.Nil, Nil -> env
  | AST.Cons (reference, rest), Cons (fact, facts) ->
      Report.value report reference fact;
      bind ?report (Environment.add env reference fact) rest facts
