# Problem Editor Plan

- Date: 2026-12-04
- Directed by: Michal
- Agent: Claude Code, Claude Opus 5.5
- Branch: problem-editor

## Goal

Check Michal's outline for the problem and formula editor ([#8](https://github.com/michalkonecny/LPPaver2/issues/8)) and turn it into a plan.

## What Was Done

- Read the problem flow: [ExampleProblems.hs](../src/LPPaver2/ExampleProblems.hs), [RunSolver.hs](../server/Requests/RunSolver.hs), [ServerState.hs](../server/ServerState.hs), [Params.vue](../lppaver2-frontend/src/Params.vue) and [proverStore.ts](../lppaver2-frontend/src/proverLink/proverStore.ts).
- Wrote the draft plan [docs/problem-editor.md](../docs/problem-editor.md), with the findings, the proposed design, the phases and the open decisions P1–P6.

### Phase 1: Reading and Printing Problems

At Michal's request, after committing the plan (`c225b7d`):

- [package.yaml](../package.yaml): added megaparsec (9.5.0 from the snapshot, with parser-combinators).
- [src/LPPaver2/ProblemText/Parse.hs](../src/LPPaver2/ProblemText/Parse.hs): the parser and checks. It builds formulas with the same functions as the DSL (`expr1`, `expr2`, `formComp`, `form2`, `formIfThenElse` and the DSL's own `not`), checked in GHCi to give `x >= y` as `y ≤ x` and `not (x <= y)` as `y < x`.
- [src/LPPaver2/ProblemText/Print.hs](../src/LPPaver2/ProblemText/Print.hs): the exact printer.
- [test/LPPaver2/ProblemText/](../test/LPPaver2/ProblemText/): parser tests and round-trip tests, including QuickCheck properties for formulas, numbers and boxes.
- Moved #8 to *In progress* in the GitHub project, and from *Upcoming* to *Current work* in [project-plan.md](../docs/project-plan.md).

### Phase 2: The Server

At Michal's request, after committing phase 1 (`af6858c`):

- [Stores.hs](../src/LPPaver2/RealConstraints/Stores.hs): `formFromStores` and `unionStoresChecked`, tested in [StoresSpec.hs](../test/LPPaver2/RealConstraints/StoresSpec.hs).
- Server: [ValidateProblem.hs](../server/Requests/ValidateProblem.hs), `addProblemChecked` in [ServerState.hs](../server/ServerState.hs), the run by hashes and `SolverFailed` in [RunSolver.hs](../server/Requests/RunSolver.hs), the example texts in [ExampleProblems.hs](../server/Requests/ExampleProblems.hs), and `ProblemRef` moved to [ProblemRef.hs](../server/ProblemRef.hs). JSON for the diagnostics is in [Export.hs](../src/LPPaver2/Export.hs).
- Frontend, only what keeps it working: the protocol types, `startRun` by the problem's hashes, and the *Run failed* message. The editor itself is phase 3.

### Phase 3: The Editor (2026-12-05)

At Michal's request, after committing phase 2 (`d26fb75`), which also added [e2e/problemEditor.mjs](../e2e/problemEditor.mjs) at Michal's request:

- [src/problems/](../lppaver2-frontend/src/problems/): `ProblemEditor.vue`, `ProblemTextField.vue`, `problemEditorStore.ts`, and `problemTexts.ts` with its tests. `validateProblem` and `exampleTexts` in [proverStore.ts](../lppaver2-frontend/src/proverLink/proverStore.ts); the run bar in [Params.vue](../lppaver2-frontend/src/Params.vue); the modal mounted in [App.vue](../lppaver2-frontend/src/App.vue).
- Found by trying it in the browser and fixed: the parameter input in the run bar was too narrow for its value, now `7em`; syntax errors listed `'-'` and the Unicode minus `'−'` separately, now the minus has one label in [Parse.hs](../src/LPPaver2/ProblemText/Parse.hs).

### Run Skill (2026-12-05)

At Michal's request (`/run-skill-generator`): [.claude/skills/run-lppaver2/](../.claude/skills/run-lppaver2/), with `SKILL.md`, the browser driver `driver.mjs` and its `package.json`. Every command in `SKILL.md` was run as written, except starting the server and `fuser -k 9160/tcp`: Michal had a server of his own running on 9160 in a VS Code terminal, which was left alone and used instead. Found while doing so: role-and-name selectors do not match the frontend's buttons, because Chrome counts the Bootstrap icon glyph in their accessible names (see the skill's Gotchas).

## Verification

- Plan: none needed, only notes changed.
- Phase 3: `stack test` passes, 161 examples; `npm run typecheck`, `npm run test:unit -- --run` (14 tests) and `npx prettier --check src` pass; `e2e/problemEditor.mjs` passes. In the browser, the editor was driven with a Playwright script (playwright-core installed in the session's scratchpad, using the installed Google Chrome, headless, against `npm run dev` and the server), with screenshots checked by eye: open the editor; load `circleEps`; *Use problem* disabled before validating; validate, shows *Valid* and the preview; an edit makes it stale; an undeclared `z` gives an error on the formula, warnings on the box, and clicking the error selects `z`; a syntax error shows its position; reloading the example asks first; *Use problem* closes the editor and sets the run bar with the `eps` input; *Run* finishes with 100% inner. The only console error is a 404, which no request of the page itself produced; most likely the browser's automatic request for `/favicon.ico`, whose link is commented out in `index.html`.
- Phase 2: `stack test` passes, 161 examples, 0 failures. Frontend: `npm run typecheck` and `npm run test:unit -- --run` (5 tests) pass, and Prettier reports no changes. End to end, a Node script, kept at Michal's request as [e2e/problemEditor.mjs](../e2e/problemEditor.mjs), drove a running server over the websocket. All 13 checks passed: the example texts arrive; invalid texts give the expected diagnostics; valid texts give hashes, parameter specifications and nodes, identical to the `circleEps` example's hashes for the same text; a validated problem and an example both run to completion by their hashes; an unknown hash and a missing parameter value each give `SolverFailed` with a readable reason. The frontend in the browser was not tried.
- Phase 1: `stack test` passes, 156 examples, 0 failures. The three round-trip properties also passed with 2000 cases each (`-m ProblemText.Print -a 2000`). Printing the example problems was checked by eye.

## Open Threads

- Michal agreed to P1–P4 and P6 as recommended. For P5 he chose to identify a run's problem by its hashes rather than keep a problem registry on the server. These choices are recorded in [D4](../docs/decisions.md#d4), and the plan was updated: copy out only the reachable nodes for a run, check for hash collisions on validation, and report an unknown hash as a run error.
- The plan's phases are done, and Michal reviewed the branch on 2026-12-05. There will be no pull request: `problem-editor` is stacked on `agentic-notes-flow`, and Michal will merge it into `main` once he is happy with the notes workflow. Without a pull request, the merge does not close #8 by itself: put `Closes #8` in the merge commit's message (GitHub closes the issue when that commit reaches `main`) or close it by hand. The plan's *Later* list has possible follow-ups.
- Drafts in the editor are lost on a page reload; saving them in browser storage is on the *Later* list.
- The box text cannot express the outward rounding of `mkBox`: `x in [0, 0.1]` gives a box slightly wider than `[0, 0.1]`, as the DSL does. This is existing behaviour, but it means that printing a box made from non-dyadic bounds does not read back to the same hash (see [problem-editor.md](../docs/problem-editor.md#library)).
- Syntax errors: megaparsec stops at the first one in each text. Error recovery, to report several, could come later if wanted.
