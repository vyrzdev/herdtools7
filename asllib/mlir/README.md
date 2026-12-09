# TypedAST

This prototype represents selected guarantees established by ASLRef’s type checker directly in the OCaml types. It includes a TypedAST representation and normalisation from successfully typed `AST.t`.

## Scope

- **Expressions:** integer and Boolean literals, integer addition, Boolean negation,
  integer and Boolean equality, conditionals, local references and `ARBITRARY`.
- **Types:** Booleans, unconstrained integers, singleton constraints and ranges.
- **Statements:** pass, sequence, conditionals, `while` loops with optional
  `looplimit`, local `let` and `var` declarations, assignment to local variables,
  and return.
- **Subprograms:** functions and procedures with ASL bodies, without parameters or arguments.

Terms also support multiplication introduced by symbolic normalisation.

Conditional expressions retain their result judgement and require a Boolean
condition and branches of the same kind. Conditional statements keep branch-local
declarations within their branch.

Assignments retain the destination's typing judgement separately from the assigned
expression's judgement. ASLRef checks mutability and type satisfaction before
normalisation; the TypedAST constructor requires agreement in kind.

While loops retain their condition, body and optional limit. The limit uses the
same source-bound representation as integer constraints because typing applies
symbolic normalisation to both. It is evaluated once before the first condition;
the condition is evaluated before each iteration. Body-local declarations stay
within the body. Later lowering must implement the iteration limit and its failure path.

## Implementation

`typedAST/representation/AST.ml` defines the model. Expressions and terms are indexed by kind; source types and typing judgements have distinct annotation structures. Statement indices carry the enclosing subprogram’s return requirement.

Source bounds distinguish fully annotated expressions (`Annotated`) from terms
with only a root judgement (`RootAnnotated`). Symbolic normalisation can produce
the latter, while leaving conditional bounds and their operand annotations intact.

Within `typedAST/normalisation/`:

- `Term.ml` handles terms and typing judgements.
- `Expression.ml` handles expressions and source types.
- `Statement.ml` and `Declaration.ml` handle statements and subprograms.
- `Environment.ml` records the kinds of local bindings.

`Pipeline.ml` exposes declaration normalisation and SSA lowering to the executable.
`SSA/representation/AST.ml` defines the structured SSA representation;
`SSA/lowering/` lowers TypedAST computations and bodies into it.

`SSA/reachability/Program.analyse` analyses lowered subprograms. Original
judgements stay unchanged; derived integer interval unions and Boolean facts
are intersected with their bounds. Symbolic judgement bounds read SSA facts.
Constants, addition, negation, equality and conditional expressions propagate
facts. Guard assumptions follow comparisons through declaration aliases.

Conditional bodies join kind-indexed result sequences. Returning arms contribute
return facts, but no continuation values. Separate reports record definition
facts and feasible conditional arms; expression sites use SSA identities, while
statement sites use structural paths (statement index, branch index, then nested
statement index; branch 0 is true). Reports describe arm entry, not termination.
Joins retain unary facts, not correlations between different results.

This is the kinded comparison baseline. Loop analysis and CLI integration are
deferred; encountering a reachable loop returns `Unsupported_loop`.

## Running

With ASLRef’s build dependencies installed in the active opam switch, run from `asllib/`:

```sh
opam exec -- dune build --root . mlir/aslmlir.exe
opam exec -- dune exec --root . mlir/aslmlir.exe -- /path/to/program.asl
```

The executable parses ASLv1, typechecks, constructs the TypedAST, and lowers it to
SSA. Multiple files are combined in command-line order before typing.

Success is silent and exits with status zero. Failures produce a diagnostic and a nonzero exit status.

## Diagnostics

- **`Unimplemented`** — a form outside the supported subset.
- **`Violation #n`** — a failed assumption of the normaliser, numbered for tracking.
- **`PrecisionLoss` / `ArbitraryInAnnotation`** — deferred handling of typing annotations with lost precision or containing `ARBITRARY`.
- **`SSA lowering failed`** — a failure after TypedAST normalisation, identifying
  the subprogram and the lowerer's diagnostic.
