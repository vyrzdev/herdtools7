module AST = Representation.AST

type site = Expression of AST.identifier | Statement of int list
type decision = { site : site; if_true : bool; if_false : bool }
type t = {
  mutable values : Environment.t;
  mutable decisions_rev : decision list;
}

let create () = { values = Environment.empty; decisions_rev = [] }
let values report = report.values
let decisions report = List.rev report.decisions_rev

let value report reference fact =
  Option.iter (fun report ->
    let fact = match Environment.find report.values reference with
      | None -> fact | Some previous -> Fact.join previous fact in
    report.values <- Environment.add report.values reference fact) report

let conditional report site if_true if_false =
  Option.iter (fun report ->
    report.decisions_rev <- {
      site; if_true = Option.is_some if_true; if_false = Option.is_some if_false;
    } :: report.decisions_rev) report
