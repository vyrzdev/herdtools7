[@@@warnerror "-42"]

module Source = Asllib.AST
module Target = Representation.AST

type error =
  | Violation of int
  | Unimplemented
  | Statement_error of Statement.error

let pp_error formatter = function
  | Violation reference -> Common.pp_error formatter (Common.Violation reference)
  | Unimplemented -> Common.pp_error formatter Common.Unimplemented
  | Statement_error error ->
      Format.fprintf formatter "Statement_error (%a)" Statement.pp_error error

let (let*) = Result.bind

let normalise_subprogram (func : Source.func) : (Target.declaration, error) result =
  (* These fields are not supported yet. Accept them only when empty;
     otherwise we would permit unsupported forms. *)
  let* () =
    match func.Source.parameters with
    | [] -> Ok ()
    | _ :: _ -> Error Unimplemented
  in
  let* () =
    match func.Source.args with
    | [] -> Ok ()
    | _ :: _ -> Error Unimplemented
  in
  let* () =
    match func.Source.recurse_limit with
    | None -> Ok ()
    | Some _ -> Error Unimplemented
  in
  let* () =
    match func.Source.qualifier with
    | None -> Ok ()
    | Some _ -> Error Unimplemented
  in
  let* () =
    match func.Source.override with
    | None -> Ok ()
    | Some _ -> Error Unimplemented
  in
  let name = func.Source.name in
  let* body =
    match func.Source.body with
    | Source.SB_ASL body -> Ok body
    | Source.SB_Primitive _ -> Error Unimplemented
  in
  match func.Source.subprogram_type, func.Source.return_type with
  | Source.ST_Function, Some _ ->
      let* body =
        Statement.normalise_statement body
        |> Result.map_error (fun error -> Statement_error error)
      in
      Ok (Target.Function { name; body })
  | Source.ST_Procedure, None ->
      let* body =
        Statement.normalise_statement body
        |> Result.map_error (fun error -> Statement_error error)
      in
      Ok (Target.Procedure { name; body })
  | (Source.ST_Getter | Source.ST_Setter), _ -> Error Unimplemented
  | Source.ST_Function, None | Source.ST_Procedure, Some _ -> Error (Violation 9) (* Functions must have a return type, Procedures must not. *)

let normalise_declaration (decl : Source.decl) =
  match decl.Source.desc with
  | Source.D_Func func -> normalise_subprogram func
  | _ -> Error Unimplemented
