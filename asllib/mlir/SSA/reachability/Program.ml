module AST = Representation.AST

type analysis = Analysis : {
  name : string;
  returned : 'return_kind Return.t option;
  report : Report.t;
} -> analysis

type error = { name : string; cause : Body.error }

let pp_error formatter { name; cause } =
  Format.fprintf formatter "Reachability analysis failed in subprogram %S: %a"
    name Body.pp_error cause

let analyse_declaration declaration =
  let analyse name body =
    let report = Report.create () in
    match Body.analyse ~report Environment.empty body with
    | Error cause -> Error { name; cause }
    | Ok { Body.returned; _ } -> Ok (Analysis { name; returned; report })
  in
  match declaration with
  | AST.Function { name; body; _ } -> analyse name body
  | AST.Procedure { name; body } -> analyse name body

let rec analyse = function
  | [] -> Ok []
  | declaration :: rest ->
      let open Result in
      bind (analyse_declaration declaration) (fun analysis ->
        map (fun rest -> analysis :: rest) (analyse rest))
