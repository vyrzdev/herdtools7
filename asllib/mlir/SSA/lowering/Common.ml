type error =
  | Unknown_reference of string
  | Missing_function_return

let pp_error formatter = function
  | Unknown_reference name ->
      Format.fprintf formatter "Unknown_reference: no SSA value for %S" name
  | Missing_function_return ->
      Format.pp_print_string formatter "Missing_function_return: function body falls through"

let (let*) = Result.bind

let rec map_result f = function
  | [] -> Ok []
  | value :: rest ->
      let* value = f value in
      let* rest = map_result f rest in
      Ok (value :: rest)
