# Problem Editor

Plan for issue [#8](https://github.com/michalkonecny/LPPaver2/issues/8): a frontend editor for problems (box and formula), replacing the example-problem dropdown.

*Status: planned 2026-12-04 from Michal's outline and an agent review; Phases 1–3 implemented, and reviewed by Michal on 2026-12-05. The branch `problem-editor` was merged into `main` without a pull request (`dd1235a`). The design decisions are recorded in [D4](decisions.md#d4).*

## Outline

As proposed by Michal:

- A *problem manager* modal replaces the example-problem dropdown in [Params.vue](../lppaver2-frontend/src/Params.vue).
- The modal has a box editor and a formula editor, both free-text fields of a suitable size, and can be filled from one of the example problems.
- Nothing is checked while typing. A *Validate* button sends the texts to the server, which parses and checks them; the result is shown with colour and a list of errors.
- The server adds the new formula and expression nodes to its stores.

## Findings from the Current Code

These shape the plan:

1. **A run names its problem.** `RunSolverRequest` carries `problemName`, and `mkParams` in [RunSolver.hs](../server/Requests/RunSolver.hs) looks it up in the static `exampleProblems` map, calling `error` if the name is unknown. The frontend, however, already identifies problems by their hashes (`Problem` in [problems.ts](../lppaver2-frontend/src/problems/problems.ts)).
1. **There is no parser.** Example problems are written with the Haskell DSL in [ExampleProblems.hs](../src/LPPaver2/ExampleProblems.hs).
1. **There is no exact printer.** `Show Expr` in [Expr.hs](../src/LPPaver2/RealConstraints/Expr.hs) prints literals as doubles, so `4498891/100000000000000` in `vcApproxSinLE` would not survive printing and parsing back. Filling the editor from an example needs a printer that is exact and whose output the parser reads back to the same hashes.
1. **The DSL folds constants.** In `vcApproxSinLE`, `58 * (1 / 1000000000)` and `(-3819831) / 4194304` are Haskell `Rational`s, so each becomes a single `ExprLit`. For a parsed text to match, the parser needs a notation for exact rational literals (see [P3](#decisions-needed)).
1. **The node push is asynchronous.** New nodes reach the frontend through the `KeepGettingFormulaNodes` subscription, sent by the publisher thread. A validation response could arrive before the nodes it refers to. The response should therefore carry its own boxes and nodes, as `ExampleProblemsResponse` already carries its boxes.
1. **Parameters are box variables.** `eps` is a variable whose value is fixed per run by `addParamValuesToBox`, without being split. The editor needs a way to declare a parameter with its default and range (`ParamSpec`).
1. **Only `<`, `≤`, `=` and `≠` exist.** `>` and `≥` are written by swapping the arguments, as the DSL already does. `not` on a comparison flips it (`formNegComp`); the parser should do the same, so that parsed examples match.
1. **The stores only grow.** Every successful validation adds nodes that are never removed. This is fine for now and belongs with run management ([#6](https://github.com/michalkonecny/LPPaver2/issues/6)).
1. **The solver unions node maps on every step.** `getStepExprs` and `getStepForms` in [BranchAndPrune.hs](../src/LPPaver2/BranchAndPrune.hs) union each step's `nodesE` and `nodesF`. A run's formula must therefore hold only its own nodes, not the server's whole stores.
1. **Equal hashes are assumed to mean equal nodes.** `addForms` in [ServerState.hs](../server/ServerState.hs) uses `Map.union`, so if a new node collided with a stored one, the stored one would silently win. With runs identified by hashes, such a collision would run a different problem from the one validated.

## Proposed Design

### Text Syntax

Box editor: one variable per line, in split order; parameters are marked as such.

```text
x in [0, 2]
y in [-1, 3/2]
param eps = 0.1 in [0, 1]
```

Formula editor: infix syntax, with ASCII and Unicode forms of each operator, so that the editor accepts what the frontend displays.

```text
(x + eps <= y and y <= z) ==> x <= z
```

| Kind | Syntax, loosest binding first |
|---|---|
| Conditional | `if F then F else F` |
| Implication | `==>`, `⇒` (right-associative) |
| Disjunction | `or`, `∨` |
| Conjunction | `and`, `∧` |
| Negation | `not`, `¬` |
| Comparison | `<`, `<=` `≤`, `=`, `!=` `≠`, `>`, `>=` `≥` (not chained) |
| Additive | `+`, `-` (left-associative) |
| Multiplicative | `*` `⋅`, `/` (left-associative) |
| Unary | `-`, `sqrt(E)`, `sin(E)`, `cos(E)` |
| Atoms | variables, numbers, `true`, `false`, parentheses |

Numbers such as `0.1`, `1e-9` and `3/2` are read as exact rationals.
No new operators: no `^`, `exp` or `log`, since adding them would change what the solver computes.

### Library

*Done in phase 1, see [Phases](#phases).*

[LPPaver2.ProblemText.Parse](../src/LPPaver2/ProblemText/Parse.hs), using megaparsec:

- `parseProblemText :: Text -> Text -> ProblemTextResult` reads the box text and the formula text and checks them together. The result has a list of `Diagnostic`s for each text and the problem, an `LPPProblemWithParamSpec`, which is present exactly when there are no errors; warnings are allowed.
- A `Diagnostic` has a severity (error or warning), a `SourceRange` and a message. A range gives the start and end both as character offsets from 0 and as lines and columns from 1.
- Errors: syntax errors (only the first one in each text), division by the number zero, a variable declared twice, an empty interval, a parameter's minimum above its maximum or its default outside its range, no variable to split, and each use of an undeclared variable.
- Warnings: a declared variable or parameter that the formula does not use, and an interval of width zero.
- `parseBoxText` and `parseFormText` read one text on its own.
- `#` starts a comment, in both texts.

[LPPaver2.ProblemText.Print](../src/LPPaver2/ProblemText/Print.hs) prints boxes and formulas in the same syntax:

- Numbers are printed exactly, as integers, finite decimals or fractions `p/q`. A decimal is preferred unless it is more than 3 characters longer than the fraction.
- A top-level chain of `and`, `or` or `==>` is printed one operand per line.
- Parsing the printed text gives the same hashes for every formula the parser can produce, and for every box whose bounds `mkBox` stores exactly, which includes all the example problems.
  `mkBox` stores an interval as a centre and a radius, rounding outwards. For other bounds, such as `[0.0095, 1]`, the stored endpoints are slightly wider, print as long fractions, and widen again when read back. This only matters for printing a box that was not made from text.

### Server

*Done in phase 2, see [Phases](#phases).*

There is no problem registry: a run identifies its problem by the hashes of its box and formula ([D4](decisions.md#d4)).

- **New request `RequestValidateProblem`** `{validationId, boxText, formulaText}`, in [ValidateProblem.hs](../server/Requests/ValidateProblem.hs). It reads the texts with `parseProblemText`. When there are no errors, it adds the box to the box store and the nodes to the expression and formula stores, all in one `modifyState`.
- **Collision check.** `addProblemChecked` in [ServerState.hs](../server/ServerState.hs) adds the nodes with `unionStoresChecked` from [Stores.hs](../src/LPPaver2/RealConstraints/Stores.hs). If a node stored under the same hash differs from the new one, validation fails with an error on the text concerned, instead of keeping the stored node.
- **Response `ResponseProblemValidated`** `{validationId, boxDiagnostics, formulaDiagnostics, result}`. `result` is null when there are errors, and otherwise holds the problem as hashes (`{scope, constraint}`), the parameter specifications (`paramSpecs`), and the problem's `boxes`, `exprs` and `forms`. Sending these with the response avoids waiting for the `KeepGettingFormulaNodes` push. The `validationId` lets the client ignore a stale response.
- **The box excludes parameters.** As before, the validated box holds only the variables to split. Parameter values are added to it for each run by `substituteParams`.
- **`RunSolverRequest`** has `problem :: {scope, constraint}` instead of `problemName`, together with the existing `paramValues`. The server looks up the box and copies the nodes reachable from the formula's root out of its stores with `formFromStores`, so that the solver does not carry the whole stores (finding 9). Example problems are run the same way. `ProblemRef`, the hashes of a problem, moved to [ProblemRef.hs](../server/ProblemRef.hs), shared with `GetEvalInfoRequest`.
- **A run that cannot start is reported, not fatal.** If the box or a node is missing, for example after the server was restarted, or a variable of the formula has no value, the server sends a `SolverRunStatusUpdate` with the new status `SolverFailed` and the reason in the new field `failure` (null otherwise), and does not start the run.
- **`ResponseExampleProblems`** has a new field `texts`, with each example's box and formula texts by name, so that the frontend can fill the editor.

### Frontend

*Done in phase 3, see [Phases](#phases).*

- **Run bar** ([Params.vue](../lppaver2-frontend/src/Params.vue)): the dropdown became the current problem's name and a *Problem…* button. Parameter values stay in the run bar, because they belong to a run, not to the problem's definition. *Run* is disabled until a problem has been chosen.
- **[ProblemEditor.vue](../lppaver2-frontend/src/problems/ProblemEditor.vue)**, a Bootstrap 5 modal (`modal-xl`) whose visibility Vue controls. It is mounted in [App.vue](../lppaver2-frontend/src/App.vue) outside the grid, whose CSS transforms would confine it to a grid cell. It has:
  - a name field and a *Load an example…* dropdown, which asks before replacing unsaved edits;
  - a box text and a formula text, monospace and resizable, sized to their content, in [ProblemTextField.vue](../lppaver2-frontend/src/problems/ProblemTextField.vue). After a validation of the current texts, each gets a green (`is-valid`) or red (`is-invalid`) border, with its errors and warnings listed below as `line:column message`. Clicking one selects its range in the text;
  - a one-paragraph summary of the syntax;
  - *Validate*, also Ctrl+Enter; a status line (validating, changed since validated, the number of errors and warnings, or valid); and, after a successful validation, the problem *as read by the prover*, using `BoxVarsShow` and `FormattedForm`, which shows how operator precedence was read;
  - *Use problem*, enabled only when the latest validation succeeded and the texts have not changed since. It makes the validated problem (hashes, parameter specifications, name and texts) the current problem of the run bar. Any edit resets the borders to neutral and dims the listed diagnostics;
  - *Cancel*, the close button and Escape, which close the editor and keep the drafts.
- **[problemEditorStore.ts](../lppaver2-frontend/src/problems/problemEditorStore.ts)** keeps the drafts, the latest validation and the current problem, so that closing and reopening the editor keeps the drafts. They are lost when the page is reloaded.
- **[proverStore.ts](../lppaver2-frontend/src/proverLink/proverStore.ts)** gained `validateProblem`, which resolves with the prover's response once the problem's box and nodes are in the store, and `exampleTexts`.
- **The problem's name** lives only in the frontend, as a label for the run bar and the run list.
- **Offsets.** The prover counts characters as code points, textareas as UTF-16 code units; `codePointOffsetToUtf16` in [problemTexts.ts](../lppaver2-frontend/src/problems/problemTexts.ts) converts.
- **When a run fails because the prover lacks the problem's nodes**, for example after a restart, the run bar says so. Validating the texts again, which the editor still holds, fixes it. An automatic retry was not added.

### Tests

- Parser: the round trip `parse (print p)` gives the same box hash and formula root hash for every example problem, and for randomly generated expressions (QuickCheck). `0.1` parses to exactly `1/10`. Precedence and associativity: `a - b - c` and `x * 1/3`. Error positions.
- Checks: each error and warning in `checkProblem`.
- Stores: `formFromStores` copies out exactly the formula's nodes and fails on a missing one; `unionStoresChecked` reports a different node under a stored hash. The server has no test suite, so its requests are checked end to end by [e2e/problemEditor.mjs](../e2e/problemEditor.mjs), run against a running server.
- Frontend unit tests ([problemTexts.spec.ts](../lppaver2-frontend/src/problems/__tests__/problemTexts.spec.ts)): a validation becomes stale after an edit of either text; the status of each field; offset conversion; textarea rows. The editor was also driven in a browser (see the [session note](../working-memory-agents/2026-12-04-michal-problem-editor.md)).

## Phases

1. Library parser, printer and checks, with tests. Can be merged on its own. *Done on 2026-12-04 (`af6858c`).*
1. Server: `ValidateProblem`, the collision check, the example texts, and the run request by hashes with its error status. *Done on 2026-12-04 (`d26fb75`), with the frontend changes needed to keep runs working.*
1. Frontend: protocol types, store, modal and run bar. *Done on 2026-12-05.*
1. Notes: [CHANGELOG.md](../CHANGELOG.md) and the decision entry ([D4](decisions.md#d4)) are done; the server protocol belongs to [F10](follow-up-register.md#ready-for-an-agent).

## Decisions

Agreed by Michal on 2026-12-04 and recorded in [D4](decisions.md#d4):

- **P1** One formula field per problem; `and` covers several constraints.
- **P2** The infix syntax above, accepting ASCII and Unicode operators. SMT-LIB belongs to the importer ([#9](https://github.com/michalkonecny/LPPaver2/issues/9)).
- **P3** The parser folds a `/` between two numbers, and a `-` in front of a number, into a single exact `ExprLit`. Nothing else is folded.
- **P4** Parameters are declared in the box text, as `param eps = 0.1 in [0, 1]`.
- **P5** No problem registry on the server. A run identifies its problem by the hashes of its box and formula, which a successful validation returns. (The agent had proposed a registry; Michal preferred hashes.)
- **P6** megaparsec, which is in the Stackage snapshot, is added to [package.yaml](../package.yaml).

## Later

- Syntax highlighting, using CodeMirror instead of textareas.
- `let` bindings in the syntax, since printing `vcApproxSinLE` repeats its shared subexpression.
- Saving and loading problems as files or in browser storage. Exporting the validated problem to an SMT file is [#15](https://github.com/michalkonecny/LPPaver2/issues/15).
- Removing unused nodes and boxes from the server's stores, with [#13](https://github.com/michalkonecny/LPPaver2/issues/13), which was split from [#6](https://github.com/michalkonecny/LPPaver2/issues/6).
- Warnings about domain problems, such as `sqrt` of a possibly negative expression.
