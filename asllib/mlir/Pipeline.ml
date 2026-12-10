[@@@warnerror "-42"]

module Source = Asllib.AST
module Normalise = Typed_ast.Normalisation.Declaration
module ShortCircuit = Short_circuit.Lowering.Declaration
module Lower = Ssa.Lowering.Declaration
module Target = Ssa.Representation.AST

type cause =
  | Normalisation_error of Normalise.error
  | Lowering_error of Lower.error

type error = {
  declaration : Source.decl;
  cause : cause;
}

let pp_declaration formatter (decl : Source.decl) =
  match decl.Source.desc with
  | Source.D_Func { Source.name; _ } -> Format.fprintf formatter "subprogram %S" name
  | Source.D_GlobalStorage { Source.name; _ } -> Format.fprintf formatter "global %S" name
  | Source.D_TypeDecl (name, _) -> Format.fprintf formatter "type %S" name
  | Source.D_Pragma (name, _) -> Format.fprintf formatter "pragma %S" name

let pp_error formatter { declaration; cause } =
  Format.fprintf formatter "@[<v>";
  if not (Asllib.ASTUtils.is_dummy_pos declaration) then
    Format.fprintf formatter "%a:@," Asllib.PP.pp_pos declaration;
  let stage =
    match cause with
    | Normalisation_error _ -> "TypedAST normalisation"
    | Lowering_error _ -> "SSA lowering"
  in
  Format.fprintf formatter "%s failed in %a:@," stage pp_declaration declaration;
  (match cause with
  | Normalisation_error cause -> Normalise.pp_error formatter cause
  | Lowering_error cause -> Lower.pp_error formatter cause);
  Format.fprintf formatter "@]"

let (let*) = Result.bind

(* Typing must have succeeded before we get here.
   AST.t does not distinguish parsed input from typed input. *)
let rec run (ast : Asllib.AST.t) : (Target.declaration list, error) result =
  match ast with
  | [] -> Ok []
  | decl :: rest ->
      let* normalised =
        Normalise.normalise_declaration decl
        |> Result.map_error (fun cause ->
               { declaration = decl; cause = Normalisation_error cause })
      in
      let desugared = ShortCircuit.lower_declaration normalised in
      let* lowered =
        Lower.lower_declaration desugared
        |> Result.map_error (fun cause ->
               { declaration = decl; cause = Lowering_error cause })
      in
      let* rest = run rest in
      Ok (lowered :: rest)
