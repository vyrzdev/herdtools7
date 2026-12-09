module AST = Representation.AST
module Values = Map.Make (Z)

(* Each table already fixes the fact's kind. Dispatch on the reference witness
   once; operation handlers do not need to recover kinds from lookup results.
   This is a fact environment, not a verifier for malformed SSA references. *)
type t = {
  integers : AST.integer Fact.t Values.t;
  booleans : AST.boolean Fact.t Values.t;
  aliases : AST.identifier Values.t;
  boolean_operations : AST.boolean AST.annotated_operation Values.t;
}

type error = Missing_reference of AST.identifier

let empty = {
  integers = Values.empty; booleans = Values.empty;
  aliases = Values.empty; boolean_operations = Values.empty;
}

let add : type k. t -> k AST.reference -> k Fact.t -> t =
 fun env reference fact ->
  match reference.AST.kind with
  | AST.Integer ->
      { env with integers = Values.add reference.AST.id fact env.integers }
  | AST.Boolean ->
      { env with booleans = Values.add reference.AST.id fact env.booleans }

let define : type k. t -> k AST.reference -> k AST.annotated_operation -> k Fact.t -> t =
 fun env reference operation fact ->
  let env = add env reference fact in
  match reference.AST.kind with
  | AST.Integer -> env
  | AST.Boolean ->
      { env with boolean_operations = Values.add reference.AST.id operation env.boolean_operations }

(* Alias edges connect same-kind SSA definitions, and point backwards. Keeping
   the edge lets assumptions on a named Boolean reach its defining comparison. *)
let add_alias env reference source =
  { env with aliases = Values.add reference.AST.id source.AST.id env.aliases }

let rec canonical env reference =
  match Values.find_opt reference.AST.id env.aliases with
  | None -> reference
  | Some id -> canonical env { reference with AST.id }

let same_reference env left right =
  Z.equal (canonical env left).AST.id (canonical env right).AST.id

let find_direct : type k. t -> k AST.reference -> k Fact.t option =
 fun env reference ->
  match reference.AST.kind with
  | AST.Integer -> Values.find_opt reference.AST.id env.integers
  | AST.Boolean -> Values.find_opt reference.AST.id env.booleans

let rec find env reference =
  let direct = find_direct env reference in
  match Values.find_opt reference.AST.id env.aliases with
  | None -> direct
  | Some id ->
      match direct, find env { reference with AST.id } with
      | None, fact | fact, None -> fact
      | Some direct, Some source -> Some (Fact.intersect direct source)

let rec refine env reference fact =
  let fact = match find env reference with
    | None -> fact | Some previous -> Fact.intersect previous fact in
  if Fact.is_empty fact then None
  else
    let env = add env reference fact in
    match Values.find_opt reference.AST.id env.aliases with
    | None -> Some env
    | Some id -> refine env { reference with AST.id } fact

let boolean_operation env reference =
  Values.find_opt (canonical env reference).AST.id env.boolean_operations

(* Only outer identities survive a region. Copy their effective facts before
   dropping branch-local aliases and comparison definitions. *)
let project ~base env =
  let copy kind facts = Values.mapi (fun id previous ->
    Option.value (find env { AST.kind; id }) ~default:previous) facts in
  { base with integers = copy AST.Integer base.integers;
              booleans = copy AST.Boolean base.booleans }

let join ~base left right =
  let left, right = project ~base left, project ~base right in
  let merge left right =
    Values.union (fun _ left right -> Some (Fact.join left right)) left right in
  { base with integers = merge left.integers right.integers;
              booleans = merge left.booleans right.booleans }

let require env reference =
  match find env reference with
  | Some fact -> Ok fact
  | None -> Error (Missing_reference reference.AST.id)

let pp_error formatter = function
  | Missing_reference id ->
      Format.fprintf formatter "No reachability fact for SSA reference %a" Z.pp_print id
