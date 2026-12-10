type error =
  | Unknown_reference of string

let pp_error formatter = function
  | Unknown_reference name ->
      Format.fprintf formatter "Unknown_reference: no SSA value for %S" name

let (let*) = Result.bind

let rec map_result f = function
  | [] -> Ok []
  | value :: rest ->
      let* value = f value in
      let* rest = map_result f rest in
      Ok (value :: rest)
