module Source = Typed_ast.Representation.AST
module Target = Representation.AST

type error = {
  declaration : Source.declaration;
  cause : Common.error;
}

let pp_error formatter { declaration; cause } =
  let name =
    match declaration with
    | Source.Function { name; _ } | Source.Procedure { name; _ } -> name
  in
  Format.fprintf formatter "@[<v>SSA lowering failed in subprogram %S:@,%a@]"
    name Common.pp_error cause

let (let*) = Result.bind

let lower (declarations : Source.declaration list) :
    (Target.declaration list, error) result =
  let supply = Common.create_supply () in
  let rec lower = function
    | [] -> Ok []
    | declaration :: rest ->
        let* lowered =
          Declaration.lower ~supply declaration
          |> Result.map_error (fun cause -> { declaration; cause })
        in
        let* rest = lower rest in
        Ok (lowered :: rest)
  in
  lower declarations
