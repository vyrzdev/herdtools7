type error =
  | Unimplemented of string
  | Missing_function_return
  | Violation of string

type supply = { mutable next : Z.t }

let create_supply () = { next = Z.zero }

let fresh supply kind : _ Representation.AST.reference =
  let id = supply.next in
  supply.next <- Z.succ id;
  { Representation.AST.kind = kind; Representation.AST.id = id }

let pp_error formatter = function
  | Unimplemented feature ->
      Format.fprintf formatter "Unimplemented: %s" feature
  | Missing_function_return ->
      Format.pp_print_string formatter
        "Function body reached the end without returning a value"
  | Violation message ->
      Format.fprintf formatter "SSA lowering invariant failed: %s" message
