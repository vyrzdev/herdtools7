type error =
  | Unknown_reference of string

let pp_error formatter = function
  | Unknown_reference name ->
      Format.fprintf formatter "Unknown_reference: no SSA value for %S" name
