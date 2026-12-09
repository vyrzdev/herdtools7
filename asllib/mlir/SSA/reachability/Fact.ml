module AST = Representation.AST

type interval = Z.t * Z.t

(* Unknown admits every value of the indexed kind. It does not mean that a
   definition has not been analysed. Empty admits no values. *)
type _ t =
  | Empty : 'kind t
  | Unknown : 'kind t
  | Integer : interval list -> AST.integer t
  | Boolean : bool -> AST.boolean t

let empty = Empty
let unknown = Unknown

let integer ranges =
  let ranges = List.filter (fun (lower, upper) -> Z.leq lower upper) ranges in
  let ranges = List.sort (fun (a, b) (c, d) ->
    let order = Z.compare a c in
    if order = 0 then Z.compare b d else order) ranges in
  let merged = List.fold_left (fun merged (lower, upper) ->
    match merged with
    | (previous_lower, previous_upper) :: rest
      when Z.leq lower (Z.succ previous_upper) ->
        (previous_lower, Z.max previous_upper upper) :: rest
    | _ -> (lower, upper) :: merged) [] ranges in
  match merged with [] -> Empty | _ -> Integer (List.rev merged)

let integer_exact value = Integer [(value, value)]
let boolean value = Boolean value

let is_empty : type k. k t -> bool = function Empty -> true | _ -> false

let integer_singleton = function
  | Integer [(lower, upper)] when Z.equal lower upper -> Some lower
  | Empty | Unknown | Integer _ -> None

let integer_remove value = function
  | Empty -> Empty
  (* Finite unions cannot express an unbounded set with one value removed. *)
  | Unknown -> Unknown
  | Integer ranges ->
      integer (List.concat_map (fun (lower, upper) ->
        if Z.lt value lower || Z.gt value upper then [(lower, upper)]
        else [(lower, Z.pred value); (Z.succ value, upper)]) ranges)

let rec intersect_ranges left right =
  match left, right with
  | [], _ | _, [] -> []
  | (a, b) :: left_rest, (c, d) :: right_rest ->
      let lower, upper = Z.max a c, Z.min b d in
      let rest =
        if Z.leq b d then intersect_ranges left_rest right
        else intersect_ranges left right_rest
      in
      if Z.leq lower upper then (lower, upper) :: rest else rest

let join : type k. k t -> k t -> k t = fun left right ->
  match left, right with
  | Empty, value | value, Empty -> value
  | Unknown, _ | _, Unknown -> Unknown
  | Integer left, Integer right -> integer (left @ right)
  | Boolean left, Boolean right ->
      if Bool.equal left right then Boolean left else Unknown

let intersect : type k. k t -> k t -> k t = fun left right ->
  match left, right with
  | Empty, _ | _, Empty -> Empty
  | Unknown, value | value, Unknown -> value
  | Integer left, Integer right -> integer (intersect_ranges left right)
  | Boolean left, Boolean right ->
      if Bool.equal left right then Boolean left else Empty

let integer_binop operation left right =
  match left, right with
  | Empty, _ | _, Empty -> Empty
  | Unknown, _ | _, Unknown -> Unknown
  | Integer left, Integer right ->
      integer (List.concat_map (fun left -> List.map (operation left) right) left)

let integer_add = integer_binop (fun (a, b) (c, d) -> Z.add a c, Z.add b d)

let integer_multiply = integer_binop (fun (a, b) (c, d) ->
  let ac, ad, bc, bd = Z.mul a c, Z.mul a d, Z.mul b c, Z.mul b d in
  Z.min (Z.min ac ad) (Z.min bc bd), Z.max (Z.max ac ad) (Z.max bc bd))

(* A bound can itself have several possible values. Enclose every interval
   it could describe; do not assume its lower and upper bounds are correlated. *)
let integer_range lower upper =
  match lower, upper with
  | Empty, _ | _, Empty -> Empty
  | Unknown, _ | _, Unknown -> Unknown
  | Integer lower, Integer upper ->
      let lower = fst (List.hd lower) in
      let upper = snd (List.hd (List.rev upper)) in
      integer [(lower, upper)]

let integer_equal left right =
  match left, right with
  | Empty, _ | _, Empty -> Empty
  | Integer [(a, b)], Integer [(c, d)] when Z.equal a b && Z.equal c d ->
      Boolean (Z.equal a c)
  | Integer left, Integer right ->
      if intersect_ranges left right = [] then Boolean false else Unknown
  | Unknown, _ | _, Unknown -> Unknown

let boolean_not = function
  | Empty -> Empty
  | Unknown -> Unknown
  | Boolean value -> Boolean (not value)

let boolean_equal left right =
  match left, right with
  | Empty, _ | _, Empty -> Empty
  | Unknown, _ | _, Unknown -> Unknown
  | Boolean left, Boolean right -> Boolean (Bool.equal left right)

let pp : type k. Format.formatter -> k t -> unit = fun formatter -> function
  | Empty -> Format.pp_print_string formatter "empty"
  | Unknown -> Format.pp_print_string formatter "unknown"
  | Boolean value -> Format.pp_print_bool formatter value
  | Integer ranges ->
      let pp_interval formatter (lower, upper) =
        if Z.equal lower upper then Z.pp_print formatter lower
        else Format.fprintf formatter "%a..%a" Z.pp_print lower Z.pp_print upper
      in
      Format.fprintf formatter "{%a}"
        (Format.pp_print_list ~pp_sep:(fun formatter () ->
          Format.pp_print_string formatter ", ") pp_interval) ranges
