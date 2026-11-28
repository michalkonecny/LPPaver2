# Changelog

## Unreleased

- Add a "Show steps" switch to the frontend, sent as the new `sendSteps` field of `RunSolverRequest`. When it is off, the server neither records nor sends the steps: the solver threads only add up the volumes decided by each step with one atomic update, without taking the server state lock, and the server sends the resulting inner, outer, given-up and todo percentages in the new `stats` field of `SolverRunStatusUpdate` (null when steps are sent, as clients then compute them from the steps). The frontend then shows only the run status, timing and these percentages. For example, `cubicReduction` with 4 threads finishes in 51 s instead of 86 s and sends 10 KB instead of 247 MB.
- Fix the volume of boxes with an excluded region, ie the regions removed by linear or simplex pruning. The frontend multiplied the excluded region's widths over all variables including the zero-width parameters, so for problems with a parameter it counted every partial cut as the whole box and reported percentages such as "Outer: 174.66%". The backend's `boxAreaD`, used for the coverage in log output, ignored the excluded region altogether. Both now subtract the part of the excluded region inside the box, over the volume variables only.
- Run the server with the parallel garbage collector turned off (`-N -qg`). On a 32-core machine the parallel collector made solver runs take about twice as long and use several times more CPU time.
- The server measures the wall clock time and the overall CPU time of each solver run and sends them with every run status update; the frontend shows them next to the run status.
- Force each step's pruning and splitting results in the solver thread before recording the step in the server state. Previously laziness deferred this work into the state update, which holds the state lock and so serialised the solver threads.
- The server no longer sends the evaluation info (expression and formula values) with every step. The frontend requests it with the new `RequestGetEvalInfo` request (answered by `ResponseEvalInfo`) when a step is focused, and caches it per run.
- Linear pruning no longer uses affine-arithmetic linearisations of nonlinear comparisons, only comparisons that are exactly linear, so its effect no longer depends on the evaluation arithmetic. AA linearisations are used only by AA simplex pruning.
- Replace the `useSimplex` switch with independent `useLinearPrune`, `useSimplexAA` and `useSimplexAD` switches in the pruning method, solver request and frontend. Linearisations are no longer selected by the evaluation arithmetic: AD corner linearisations also work with affine evaluation (using ball enclosures of the affine values), AA and AD linearisations are combined into one LP when both are enabled, and AA simplex has no effect under interval evaluation.
- Replace the `CanLineariseEval` and `CanProvideSimplexRelaxations` classes with explicit relaxation sources (`exactRelaxation`, `affineRelaxations`, `adCornerRelaxations`) combined by `relaxComparisonWith`; `linearPruneWith` and `simplexPrune` now take the resulting relaxation function instead of evaluated expression values.
- Make `simplexPrune` a pure function; the simplex-method solver no longer requires IO.
- Pin simplex-method to `03b1e35`, which drops the `MonadIO` requirement from the two-phase simplex solver.
- Collect formula variables by visiting each reachable formula and expression hash once, avoiding repeated expansion of shared DAGs.
- Share affine source-variable preparation across comparisons within each ordinary or simplex pruning call.
- Skip simplex objectives for volume variables absent from the extracted constraints, preserving their domains and feasibility checks.
- Leave parameter domains unchanged during bound application while continuing to detect contradictory parameter bounds.
- Reuse the filtered relaxation coefficients when constructing simplex constraints and remove an unreachable empty-map check.
- Scope the simplex-method dependency to the library component that imports it.
- Pin the AERN2 affine package to upstream `michalkonecny/aern2` at `c507b29`, where the reciprocal intercept provenance fix (`6eac549`) is integrated, instead of the temporary `rasheedja/aern2` fork. This retains upstream trigonometric and reciprocal fallback fixes while preserving independent reciprocal intercept uncertainty.
- Test that ordinary and simplex pruning retain feasible points for independent reciprocal expressions with matching ranges, in both interval and affine arithmetic.
- Pin simplex-method to `9d59ab1` for Bland's anti-cycling rule and removal of artificial basic variables before phase two, retaining the earlier merged fixes and cleanups.
- Test that square-root simplex pruning tightens strictly positive domains while retaining generated feasible boundary points.
- Reuse `isCertainlyNonZero` when guarding interval reciprocals instead of maintaining a duplicate endpoint predicate.
- Use the existing exact `rational` conversion for affine coefficients instead of a local MPFloat conversion wrapper.
- Remove the duplicate `simplexPruneWithEvalValues` entry point; use `simplexPrune` with its existing evaluated-expression argument.
