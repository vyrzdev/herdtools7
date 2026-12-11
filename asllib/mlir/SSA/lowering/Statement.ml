module Source = Short_circuit.Representation.AST
module Target = Representation.AST
module Names = Environment.Names

let (let*) = Result.bind

(* Internal construction state. Keep operations alone until the enclosing
   conditional or subprogram can supply the real terminator. *)
type lowered_region =
  | Complete of Target.subprogram_region
  | AwaitingTerminator of Target.subprogram_operation list

let rec lower_conditional_arm env body ~side ~shared_changes =
  let incoming = env.Environment.bindings in
  let env = Environment.fork env in
  let changes = ref Names.empty in
  let bind name result =
    Environment.bind env name result;
    (* Typing forbids shadowing an in-scope name. Only names present at arm entry
       can escape; this also applies to results of nested conditionals. *)
    if Names.mem name incoming then
      changes := Names.add name result !changes
  in
  let finish operations terminator =
    let operations = List.rev operations in
    Ok (Complete { Target.operations; terminator })
  in
  (* The pending list flattens sequences without repeatedly appending operations. *)
  let rec lower operations (pending : Source.statement list) =
    match pending with
    | [] ->
        (* Publish at the arm's natural end. Returns and unreachable
           continuations go straight to finish without publishing changes. *)
        Names.iter
          (fun name value ->
            let if_true, if_false =
              match Names.find_opt name !shared_changes with
              | Some values -> values
              | None ->
                  let value = Names.find name incoming in
                  (value, value)
            in
            let values =
              match side with
              | `If_true -> (value, if_false)
              | `If_false -> (if_true, value)
            in
            shared_changes := Names.add name values !shared_changes)
          !changes;
        Ok (AwaitingTerminator (List.rev operations))
    | Source.Pass :: rest -> lower operations rest
    | Source.Sequence (first, second) :: rest ->
        lower operations (first :: second :: rest)
    | Source.Conditional { condition; if_true; if_false } :: rest ->
        let* operation, bindings = lower_conditional env condition if_true if_false in
        List.iter (fun (name, result) -> bind name result) bindings;
        let operations = operation :: operations in
        (* A yielding branch can have no changes. Inspect the output terminators,
           not the change map, to decide whether the following statements are reachable. *)
        (match operation with
        | Target.Conditional { if_true = { Target.terminator = Target.Yield _; _ }; _ }
        | Target.Conditional { if_false = { Target.terminator = Target.Yield _; _ }; _ }
        | Target.LocalDecl _ -> lower operations rest
        | Target.Conditional _ -> finish operations Target.Unreachable)
    | Source.ImmutableDeclaration { name; initialiser = rhs } :: rest
    | Source.MutableDeclaration { name; initialiser = rhs } :: rest
    | Source.MutableAssignment { target = Source.Variable name; rhs } :: rest ->
        (* Resolve the RHS and its judgements before changing the source binding. *)
        let* rhs = AnnotatedExpression.lower_expression env rhs in
        let result = Environment.fresh_source_identity env in
        bind name result;
        lower (Target.LocalDecl (result, rhs) :: operations) rest
    | Source.FunctionReturn expr :: _ ->
        let* atom = AnnotatedExpression.lower_expression env expr in
        finish operations (Target.FunctionReturn atom)
    | Source.ProcedureReturn :: _ ->
        finish operations Target.ProcedureReturn
  in
  lower [] [ body ]

and lower_conditional env condition if_true if_false =
  let* condition = AnnotatedExpression.lower_expression env condition in
  (* A branch's local changes are not its complete yield: it must also forward
     incoming values changed only by the other yielding branch.
     With incoming x0 and y0:
       true changes:  x -> x1
       false changes: y -> y1
       shared map:    x -> (x1, x0), y -> (y0, y1)
       true yield:    [x1; y0]
       false yield:   [x0; y1]
     Fold the shared map once to keep result identities and both yields in order.
     TODO: Benchmark this shared change-map approach against other approaches. *)
  let shared_changes = ref Names.empty in
  let* if_true =
    lower_conditional_arm env if_true ~side:`If_true ~shared_changes
  in
  let* if_false =
    lower_conditional_arm env if_false ~side:`If_false ~shared_changes
  in
  let bindings, if_true_values, if_false_values =
    Names.fold
      (fun name (if_true, if_false) (bindings, if_true_values, if_false_values) ->
        let result = Environment.fresh_source_identity env in
        ((name, result) :: bindings, if_true :: if_true_values, if_false :: if_false_values))
      !shared_changes ([], [], [])
  in
  let bindings = List.rev bindings in
  let results = List.map snd bindings in
  let finish_branch values = function
    | Complete region -> region
    | AwaitingTerminator operations ->
        { Target.operations; terminator = Target.Yield values }
  in
  let if_true = finish_branch (List.rev if_true_values) if_true in
  let if_false = finish_branch (List.rev if_false_values) if_false in
  (* The caller installs these bindings. An enclosing arm also records which
     of them update its outer variables; a subprogram body only installs them. *)
  Ok (Target.Conditional { results; condition; if_true; if_false }, bindings)

(* Keep this separate from arm lowering: whole bodies update bindings without
   maintaining or publishing a change map. New statement forms need handling
   in both traversals. *)
let lower_subprogram_body env body =
  let finish operations terminator =
    Ok (Complete { Target.operations = List.rev operations; terminator })
  in
  (* The pending list flattens sequences without repeatedly appending operations. *)
  let rec lower operations (pending : Source.statement list) =
    match pending with
    | [] -> Ok (AwaitingTerminator (List.rev operations))
    | Source.Pass :: rest -> lower operations rest
    | Source.Sequence (first, second) :: rest ->
        lower operations (first :: second :: rest)
    | Source.Conditional { condition; if_true; if_false } :: rest ->
        let* operation, bindings = lower_conditional env condition if_true if_false in
        List.iter (fun (name, result) -> Environment.bind env name result) bindings;
        let operations = operation :: operations in
        (match operation with
        | Target.Conditional { if_true = { Target.terminator = Target.Yield _; _ }; _ }
        | Target.Conditional { if_false = { Target.terminator = Target.Yield _; _ }; _ }
        | Target.LocalDecl _ -> lower operations rest
        | Target.Conditional _ -> finish operations Target.Unreachable)
    | Source.ImmutableDeclaration { name; initialiser = rhs } :: rest
    | Source.MutableDeclaration { name; initialiser = rhs } :: rest
    | Source.MutableAssignment { target = Source.Variable name; rhs } :: rest ->
        (* Resolve the RHS and its judgements before changing the source binding. *)
        let* rhs = AnnotatedExpression.lower_expression env rhs in
        let result = Environment.fresh_source_identity env in
        Environment.bind env name result;
        lower (Target.LocalDecl (result, rhs) :: operations) rest
    | Source.FunctionReturn expr :: _ ->
        let* atom = AnnotatedExpression.lower_expression env expr in
        finish operations (Target.FunctionReturn atom)
    | Source.ProcedureReturn :: _ -> finish operations Target.ProcedureReturn
  in
  lower [] [ body ]
