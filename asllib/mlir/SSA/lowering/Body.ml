[@@@warning "-42"]

module Source = Typed_ast.Representation.AST
module Target = Representation.AST

let (let*) = Result.bind

(* Keep fallthrough environments until the enclosing operation chooses its
   yield shape. Returns do not depend on that shape. *)
type _ control =
  | Continue : Environment.t -> 'return_kind control
  | Returned : 'kind Target.annotated_computation -> 'kind control
  | ProcedureReturned : Target.procedure_return control
  | Stopped : 'return_kind control

type 'return_kind region = {
  statements : 'return_kind Target.body_statement list;
  control : 'return_kind control;
}

let close : type r s.
    fallthrough:(Environment.t -> ((r, s) Target.body_exit, Common.error) result) ->
    r region -> ((r, s) Target.body, Common.error) result =
 fun ~fallthrough region ->
  let exit : ((r, s) Target.body_exit, Common.error) result =
    match region.control with
    | Continue env -> fallthrough env
    | Returned value -> Ok (Target.Return value)
    | ProcedureReturned -> Ok Target.ProcedureReturn
    | Stopped -> Ok Target.Unreachable
  in
  let* exit = exit in
  Ok { Target.statements = region.statements; Target.exit = exit }

type join = Join : {
    results : 'shape Target.references;
    environment : Environment.t;
    values : Environment.t -> ('shape Target.references, Common.error) result;
  } -> join

let make_join ~supply ~env continuing =
  let rec changed reference name = function
    | [] -> Ok false
    | branch :: rest ->
        let* value = Environment.find reference.Target.kind name branch in
        if Z.equal reference.Target.id value.Target.id then changed reference name rest
        else Ok true
  in
  let rec build environment = function
    | [] -> Ok (Join {
        results = Target.Nil; environment; values = (fun _ -> Ok Target.Nil);
      })
    | (name, Environment.Binding { reference; _ }) :: rest ->
        let* needs_join = changed reference name continuing in
        if not needs_join then build environment rest
        else
          let result = Common.fresh supply reference.Target.kind in
          let* environment = Environment.replace name result environment in
          let* Join tail = build environment rest in
          Ok (Join {
            results = Target.Cons (result, tail.results);
            environment = tail.environment;
            values = (fun branch ->
              let* value = Environment.find reference.Target.kind name branch in
              let* rest = tail.values branch in
              Ok (Target.Cons (value, rest)));
          })
  in
  (* Include changes relative to the incoming value even with only one live
     branch: a definition inside that branch cannot escape its region. *)
  build env (Environment.bindings env)

type loop_bindings = LoopBindings : {
    initial_values : 'shape Target.references;
    parameters : 'shape Target.references;
    results : 'shape Target.references;
    header_environment : Environment.t;
    result_environment : Environment.t;
    values : Environment.t -> ('shape Target.references, Common.error) result;
  } -> loop_bindings

let make_loop_bindings ~supply ~env body =
  let rec build header_environment result_environment = function
    | [] -> Ok (LoopBindings {
        initial_values = Target.Nil; parameters = Target.Nil; results = Target.Nil;
        header_environment; result_environment; values = (fun _ -> Ok Target.Nil);
      })
    | (name, Environment.Binding { reference; _ }) :: rest ->
        let parameter = Common.fresh supply reference.Target.kind in
        let result = Common.fresh supply reference.Target.kind in
        let* header_environment = Environment.replace name parameter header_environment in
        let* result_environment = Environment.replace name result result_environment in
        let* LoopBindings tail = build header_environment result_environment rest in
        Ok (LoopBindings {
          initial_values = Target.Cons (reference, tail.initial_values);
          parameters = Target.Cons (parameter, tail.parameters);
          results = Target.Cons (result, tail.results);
          header_environment = tail.header_environment;
          result_environment = tail.result_environment;
          values = (fun body_environment ->
            let* value = Environment.find reference.Target.kind name body_environment in
            let* rest = tail.values body_environment in
            Ok (Target.Cons (value, rest)));
        })
  in
  build env env (Assigned.outer_bindings ~env body)

let yielding values env =
  let* values = values env in
  Ok (Target.Yield values)

let lower_declaration ~supply ~env ~mutable_ name source_type initialiser =
  let kind = Source.kind_of_expression initialiser in
  let* value = Computation.lower_annotated ~supply ~env initialiser in
  let* source_type =
    match source_type with
    | None -> Ok None
    | Some source_type ->
        let* source_type = Computation.lower_source_type ~supply ~env source_type in
        Ok (Some source_type)
  in
  let result = Common.fresh supply kind in
  let* env = Environment.declare ~mutable_ name result env in
  Ok (env, Target.SourceDecl {
    Target.name = name; Target.source_type = source_type;
    Target.result = result; Target.value = value;
  })

let rec lower_region : type r.
    supply:Common.supply -> env:Environment.t -> r Source.statement ->
    (r region, Common.error) result =
 fun ~supply ~env body ->
  let finish statements control = { statements = List.rev statements; control } in
  let rec lower_pending :
      Environment.t -> r Target.body_statement list -> r Source.statement list ->
      (r region, Common.error) result =
   fun env statements -> function
    | [] -> Ok (finish statements (Continue env))
    | Source.Pass :: rest -> lower_pending env statements rest
    | Source.Sequence (first, second) :: rest ->
        lower_pending env statements (first :: second :: rest)
    | Source.Return value :: _ ->
        let* value = Computation.lower_annotated ~supply ~env value in
        Ok (finish statements (Returned value))
    | Source.ProcedureReturn :: _ -> Ok (finish statements ProcedureReturned)
    | Source.ImmutableDeclaration { name; source_type; initialiser } :: rest ->
        let* env, declaration =
          lower_declaration ~supply ~env ~mutable_:false name source_type initialiser
        in
        lower_pending env (declaration :: statements) rest
    | Source.MutableDeclaration { name; source_type; initialiser } :: rest ->
        let* env, declaration =
          lower_declaration ~supply ~env ~mutable_:true name source_type initialiser
        in
        lower_pending env (declaration :: statements) rest
    | Source.Assignment { name; judgement; value } :: rest ->
        (* Discard the target judgement: typing already checked the source
           binding's contract. Keep the RHS judgements for the new SSA value. *)
        let kind = Source.kind_of_typing_judgement judgement in
        let* value = Computation.lower_annotated ~supply ~env value in
        let result = Common.fresh supply kind in
        let* env = Environment.assign name result env in
        lower_pending env (Target.LocalDecl {
          Target.result = result; Target.value = value;
        } :: statements) rest
    | Source.Conditional (condition, if_true, if_false) :: rest ->
        let* condition = Computation.lower_annotated ~supply ~env condition in
        let* if_true = lower_region ~supply ~env if_true in
        let* if_false = lower_region ~supply ~env if_false in
        let continuing = List.filter_map (fun region ->
          match region.control with Continue env -> Some env | _ -> None
        ) [if_true; if_false] in
        let* Join join = make_join ~supply ~env continuing in
        let* if_true = close ~fallthrough:(yielding join.values) if_true in
        let* if_false = close ~fallthrough:(yielding join.values) if_false in
        let statement = Target.Conditional {
          condition; results = join.results; if_true; if_false;
        } in
        (match continuing with
        | [] -> Ok (finish (statement :: statements) Stopped)
        | _ :: _ -> lower_pending join.environment (statement :: statements) rest)
    | Source.While { condition; limit; body } :: rest ->
        let* limit =
          match limit with
          | None -> Ok None
          | Some limit ->
              let* limit = Computation.lower_source_bound ~supply ~env limit in
              Ok (Some limit)
        in
        let* LoopBindings loop = make_loop_bindings ~supply ~env body in
        let* condition =
          Computation.lower_annotated ~supply ~env:loop.header_environment condition
        in
        let* body = lower_region ~supply ~env:loop.header_environment body in
        let* body = close ~fallthrough:(yielding loop.values) body in
        let statement = Target.While {
          initial_values = loop.initial_values; parameters = loop.parameters;
          results = loop.results; condition; limit; body;
        } in
        lower_pending loop.result_environment (statement :: statements) rest
  in
  lower_pending env [] [body]

let lower ~supply ~env ~fallthrough body =
  let* region = lower_region ~supply ~env body in
  close ~fallthrough:(fun _ ->
    match fallthrough with
    | Some exit -> Ok exit
    | None -> Error Common.Missing_function_return
  ) region
