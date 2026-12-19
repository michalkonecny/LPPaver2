# Changelog

Notable changes to LPPaver2, newest first. Until LPPaver2 has releases, changes are recorded under dated headings rather than under version numbers.

## Contents

- [2026-12](#2026-12)
  - [2026-12-19](#2026-12-19): showing a run also sets the run bar (D6)
  - [2026-12-05](#2026-12-05): run list and switching between runs; run manager plan (D5); problem editor in the frontend; a skill and browser driver for running LPPaver2; a tidier run bar that fits its content
  - [2026-12-04](#2026-12-04): problem editor plan; reading and printing problems as text; validating problems on the server and running them by their hashes
- [2026-11](#2026-11)
  - [2026-11-28](#2026-11-28): notes workflow; changelog organised by date; "Show steps" switch, much faster runs without steps
  - [2026-11-14](#2026-11-14): correct volumes of boxes with excluded regions; run timing; server parallelism fixes; simplex-method pinned to `03b1e35`
  - [2026-11-13](#2026-11-13): evaluation info sent on demand; linear pruning uses only exactly linear comparisons
- [2026-10](#2026-10)
  - [2026-10-31](#2026-10-31): separate switches for linear, AA simplex and AD simplex pruning; explicit relaxation sources
  - [2026-10-22](#2026-10-22): `simplexPrune` made pure
  - [2026-10-09](#2026-10-09): AERN2 pinned to upstream; tests for reciprocal pruning
  - [2026-10-04](#2026-10-04): fixes and clean-ups in pruning and simplex; simplex-method and AERN2 pins
- [Before 2026-10-04](#before-2026-10-04)

Each entry starts with an area tag: **solver**, **pruning**, **server**, **frontend**, **deps**, **tests** or **notes**, and ends with who directed the change and the commit, when known.
Entries before 2026-11-28 were originally in a single "Unreleased" section; their dates are those of the commits that last changed them.

To add an entry: put it under today's `### YYYY-MM-DD` heading, creating the heading (and the `## YYYY-MM` month heading) if needed, and add or update the date's line in the contents above. When merging between forks, combine entries with the same date under one heading.

## 2026-12

### 2026-12-19

- **frontend** *Show* in the run list now also sets the run bar to the shown run's problem, parameter values and solver settings ([D6](docs/decisions.md#d6), replacing R4 of D5). The problem editor's texts change to the run's problem too, unless they hold edits that have not been used, which are kept. The status line no longer names the shown run's problem, since it is now always the run bar's. The shown run's row also gets a *Show* button once the run bar has changed, to set it back to the run. [#6](https://github.com/michalkonecny/LPPaver2/issues/6) (Michal)
- **tests** Store tests for showing a run, the first frontend tests that import Pinia. Under Node 25 that failed, because Node's own `localStorage`, which does not work without a storage file, hides jsdom's; [vitest.config.ts](lppaver2-frontend/vitest.config.ts) turns Node's off where Node has it. (Michal)

### 2026-12-05

- **frontend** The browser asks before the tab or window is closed or reloaded, when that would lose something: a run of the page session, or edits in the problem editor that have not been used. A fresh page, or one with a problem chosen but not run, closes without asking. [#6](https://github.com/michalkonecny/LPPaver2/issues/6) (Michal)
- **frontend** A list of the runs of the page session: the *Runs* button at the right of the run status line opens a table of the runs, newest first, with each run's number, problem and parameter values, settings, start time, status and timing, number of steps and percentages. *Show* makes an earlier run the shown one, with its steps, paving and evaluation info; it does not change the run bar. While a run is underway, no other run can be shown, and *Use problem* in the problem editor is disabled, so only one run can be underway at a time. The status line starts with the shown run's number, such as "#3", and names its problem when it is not the run bar's. A run without steps now shows its problem instead of an empty view, and the status line no longer shows "0 step(s)" and percentages before a problem has been run. [#6](https://github.com/michalkonecny/LPPaver2/issues/6) (Michal)
- **notes** Plan the run manager in [run-manager.md](docs/run-manager.md): a list of the runs of the page session, switching between them but not during a run, and a confirmation before the tab is closed or reloaded. Removing runs and memory figures were split off into [#13](https://github.com/michalkonecny/LPPaver2/issues/13), with a draft design in [run-memory.md](docs/run-memory.md). The design is recorded as decision [D5](docs/decisions.md#d5). [#6](https://github.com/michalkonecny/LPPaver2/issues/6) (Michal)
- **frontend** Replace the example-problem dropdown with a problem editor: the *Problem…* button in the run bar opens a modal with a box text and a formula text, which can be filled from an example. *Validate* (or Ctrl+Enter) sends the texts to the prover, then marks each text green or red and lists its errors and warnings; clicking one selects it in the text. A valid problem is shown as the prover read it, and *Use problem* makes it the problem that runs are started with. Syntax errors no longer list the Unicode minus separately. [#8](https://github.com/michalkonecny/LPPaver2/issues/8) (Michal)
- **frontend** Tidy the run bar at the top of the page. It is now above the panel grid and as tall as its content, instead of one grid row whose height came from the window height, which gave it a scrollbar and hid the run status on shorter windows. Its controls are small and in groups (the problem and its parameters; the solver settings with *Show steps* and *Run*), which wrap as wholes on narrow windows instead of breaking labels word by word. The run status has a line of its own, which also says when there is no problem or no run yet. The panels share the rest of the window height, recomputed when the window is resized. (Michal)
- **tests** Add the Claude Code skill [run-lppaver2](.claude/skills/run-lppaver2/SKILL.md): how to build, start, drive and stop the server and the frontend, with a line-command driver that controls the frontend in headless Chrome through playwright-core. (Michal)

### 2026-12-04

- **notes** Plan the problem editor in [problem-editor.md](docs/problem-editor.md) and record its design as decision [D4](docs/decisions.md#d4). [#8](https://github.com/michalkonecny/LPPaver2/issues/8) (Michal, `c225b7d`)
- **solver** Read problems from text and print them back exactly, for the problem editor: the new modules [LPPaver2.ProblemText.Parse](src/LPPaver2/ProblemText/Parse.hs) and [LPPaver2.ProblemText.Print](src/LPPaver2/ProblemText/Print.hs). A problem is a box text, such as `x in [0, 2]` and `param eps = 0.1 in [0, 1]`, and a formula text, such as `x + eps <= y and y <= z ==> x <= z`. Numbers are read exactly, as rationals. Reading reports errors and warnings with their positions, such as undeclared or unused variables. Every example problem prints and reads back with the same hashes. Adds the dependency megaparsec. [#8](https://github.com/michalkonecny/LPPaver2/issues/8) (Michal, `af6858c`)
- **server** New request `RequestValidateProblem`, answered by `ResponseProblemValidated`: the server reads a problem from its box and formula texts and reports errors and warnings. If there are none, it adds the problem's box and nodes to its stores, refusing them if a hash collides with a different stored node, and sends back the problem's hashes, parameter specifications and nodes. `RunSolverRequest` now identifies the problem by these hashes (`problem: {scope, constraint}`) instead of by `problemName`, for example problems too. A run whose problem the server does not have, or whose parameters lack a value, gets the new status `SolverFailed` with the reason in the new field `failure`, instead of an `error` in the server. `ResponseExampleProblems` also sends each example as editor texts (`texts`). The frontend starts runs by the problem's hashes and shows why a run failed. The new script [e2e/problemEditor.mjs](e2e/problemEditor.mjs) checks these requests against a running server. [#8](https://github.com/michalkonecny/LPPaver2/issues/8) (Michal)

## 2026-11

### 2026-11-28

- **notes** Organise this changelog under dated headings, newest first, with a contents list, until LPPaver2 has releases. Add the layered notes workflow ([notes-workflow.md](docs/notes-workflow.md)): the agent guide [AGENTS.md](AGENTS.md), which [CLAUDE.md](CLAUDE.md) imports, the index [README.md](docs/README.md), [decisions.md](docs/decisions.md), [ideas.md](docs/ideas.md), [follow-up-register.md](docs/follow-up-register.md) and the dated working-memory notes in [working-memory-agents/](working-memory-agents/), linked to the GitHub project [LPPaver2 development](https://github.com/users/michalkonecny/projects/3). [#11](https://github.com/michalkonecny/LPPaver2/issues/11) (Michal)
- **frontend** Add a "Show steps" switch to the frontend, sent as the new `sendSteps` field of `RunSolverRequest`. When it is off, the server neither records nor sends the steps: the solver threads only add up the volumes decided by each step with one atomic update, without taking the server state lock, and the server sends the resulting inner, outer, given-up and todo percentages in the new `stats` field of `SolverRunStatusUpdate` (null when steps are sent, as clients then compute them from the steps). The frontend then shows only the run status, timing and these percentages. For example, `cubicReduction` with 4 threads finishes in 51 s instead of 86 s and sends 10 KB instead of 247 MB. [#3](https://github.com/michalkonecny/LPPaver2/issues/3) (Michal, `5a53f6d`)

### 2026-11-14

- **solver** Fix the volume of boxes with an excluded region, ie the regions removed by linear or simplex pruning. The frontend multiplied the excluded region's widths over all variables including the zero-width parameters, so for problems with a parameter it counted every partial cut as the whole box and reported percentages such as "Outer: 174.66%". The backend's `boxAreaD`, used for the coverage in log output, ignored the excluded region altogether. Both now subtract the part of the excluded region inside the box, over the volume variables only. (Michal, `b76cb17`)
- **server** Run the server with the parallel garbage collector turned off (`-N -qg`). On a 32-core machine the parallel collector made solver runs take about twice as long and use several times more CPU time. (Michal, `b2bf8c8`)
- **server** The server measures the wall clock time and the overall CPU time of each solver run and sends them with every run status update; the frontend shows them next to the run status. (Michal, `210f11d`)
- **server** Force each step's pruning and splitting results in the solver thread before recording the step in the server state. Previously laziness deferred this work into the state update, which holds the state lock and so serialised the solver threads. (Michal, `6f5b648`)
- **deps** Pin simplex-method to `03b1e35`, which drops the `MonadIO` requirement from the two-phase simplex solver. (Junaid, `9d6ed08`)

### 2026-11-13

- **server** The server no longer sends the evaluation info (expression and formula values) with every step. The frontend requests it with the new `RequestGetEvalInfo` request (answered by `ResponseEvalInfo`) when a step is focused, and caches it per run. (Michal, `8886475`)
- **pruning** Linear pruning no longer uses affine-arithmetic linearisations of nonlinear comparisons, only comparisons that are exactly linear, so its effect no longer depends on the evaluation arithmetic. AA linearisations are used only by AA simplex pruning. (Michal, `4ec1731`)

## 2026-10

### 2026-10-31

- **pruning** Replace the `useSimplex` switch with independent `useLinearPrune`, `useSimplexAA` and `useSimplexAD` switches in the pruning method, solver request and frontend. Linearisations are no longer selected by the evaluation arithmetic: AD corner linearisations also work with affine evaluation (using ball enclosures of the affine values), AA and AD linearisations are combined into one LP when both are enabled, and AA simplex has no effect under interval evaluation. (Michal, `89df346`)
- **pruning** Replace the `CanLineariseEval` and `CanProvideSimplexRelaxations` classes with explicit relaxation sources (`exactRelaxation`, `affineRelaxations`, `adCornerRelaxations`) combined by `relaxComparisonWith`; `linearPruneWith` and `simplexPrune` now take the resulting relaxation function instead of evaluated expression values. (Michal, `89df346`)

### 2026-10-22

- **pruning** Make `simplexPrune` a pure function; the simplex-method solver no longer requires IO. (Junaid, `c065c27`)

### 2026-10-09

- **deps** Pin the AERN2 affine package to upstream `michalkonecny/aern2` at `c507b29`, where the reciprocal intercept provenance fix (`6eac549`) is integrated, instead of the temporary `rasheedja/aern2` fork. This retains upstream trigonometric and reciprocal fallback fixes while preserving independent reciprocal intercept uncertainty. (Junaid, `159d564`)
- **tests** Test that ordinary and simplex pruning retain feasible points for independent reciprocal expressions with matching ranges, in both interval and affine arithmetic. (Junaid, `6a80c4d`)

### 2026-10-04

- **solver** Collect formula variables by visiting each reachable formula and expression hash once, avoiding repeated expansion of shared DAGs. (Junaid, `79fef2c`)
- **pruning** Share affine source-variable preparation across comparisons within each ordinary or simplex pruning call. (Junaid, `0bf3ed5`)
- **pruning** Skip simplex objectives for volume variables absent from the extracted constraints, preserving their domains and feasibility checks. (Junaid, `e48173c`)
- **pruning** Leave parameter domains unchanged during bound application while continuing to detect contradictory parameter bounds. (Junaid, `f99d9ad`)
- **pruning** Reuse the filtered relaxation coefficients when constructing simplex constraints and remove an unreachable empty-map check. (Junaid, `1f9e7d4`)
- **deps** Scope the simplex-method dependency to the library component that imports it. (Junaid, `9bef544`)
- **deps** Pin simplex-method to `9d59ab1` for Bland's anti-cycling rule and removal of artificial basic variables before phase two, retaining the earlier merged fixes and cleanups. (Junaid, `95b4b53`)
- **tests** Test that square-root simplex pruning tightens strictly positive domains while retaining generated feasible boundary points. (Junaid, `3563246`)
- **solver** Reuse `isCertainlyNonZero` when guarding interval reciprocals instead of maintaining a duplicate endpoint predicate. (Junaid, `d63e946`)
- **solver** Use the existing exact `rational` conversion for affine coefficients instead of a local MPFloat conversion wrapper. (Junaid, `c0ac890`)
- **pruning** Remove the duplicate `simplexPruneWithEvalValues` entry point; use `simplexPrune` with its existing evaluated-expression argument. (Junaid, `54d6aaa`)

## Before 2026-10-04

There was no changelog before 2026-10-04. See the git history, which starts with `cb63fb0` on 2025-07-12, and [background.md](docs/background.md).
