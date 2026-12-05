# Run Manager Plan

- Date: 2026-12-05
- Directed by: Michal
- Agent: Claude Code, Claude Opus 5.5
- Branch: `run-manager`, from `main` at `c79595d`

## Goal

Michal: help plan the work for the run manager ([#6](https://github.com/michalkonecny/LPPaver2/issues/6)). The issue asks for a list of completed runs, selecting a run to show, the approximate memory use of each run, and removing past runs to save memory.

## What Was Done

- Read the run flow on both sides: [ServerState.hs](../server/ServerState.hs), [Connection.hs](../server/Connection.hs), [runServer.hs](../server/runServer.hs), [RunSolver.hs](../server/Requests/RunSolver.hs), [FormulaNodes.hs](../server/Requests/FormulaNodes.hs), [EvalInfo.hs](../server/Requests/EvalInfo.hs), [proverStore.ts](../lppaver2-frontend/src/proverLink/proverStore.ts), [stepsStore.ts](../lppaver2-frontend/src/steps/stepsStore.ts) and [Params.vue](../lppaver2-frontend/src/Params.vue).
- Wrote a first draft of [docs/run-manager.md](../docs/run-manager.md), covering the whole of #6 as it then stood, with decisions R1–R7. It was then narrowed (see below).
- Kept the notes in sync: [project-plan.md](../docs/project-plan.md) now has #6 under *Current work*, and #8 and #11 under *Recently finished*, as on the GitHub project board. Also updated the index in [docs/README.md](../docs/README.md), added an entry to [CHANGELOG.md](../CHANGELOG.md), and fixed the stale merge status in [problem-editor.md](../docs/problem-editor.md). #6 was already *In progress* on the board.

The findings that most affect the plan:

- The server state is per connection, so runs last only for the page session.
- Steps add their boxes and nodes to the shared stores, so deleting a run frees little unless the stores are cleaned up.
- The node subscription sends coalesced differences, so removed nodes must be sent through the subscription too. Otherwise, removing a run and rerunning its problem at once can leave the client without nodes.

### Narrowed Scope

After reading the first draft, Michal asked for these changes:

- Split removal and memory into a new issue. Created [#13](https://github.com/michalkonecny/LPPaver2/issues/13), *Remove past runs and show their memory use*, and added it to the project as *Backlog*. Trimmed #6's checklist to the run list, switching and the leaving confirmation, with a pointer to #13. The removal and memory design moved to [docs/run-memory.md](../docs/run-memory.md), keeping R5 and R6.
- Make switching impossible while a run is underway (now R3, decided). This also covers *Use problem* in the problem editor, which switches the view; R9 asks how.
- Leave aborting a run to a future issue, which Michal will create. R7 (*Stop*) was dropped; until runs can be aborted, a running run cannot be removed.
- Ask for confirmation when the tab or window is closed or reloaded, with a `beforeunload` handler. R8 asks whether always or only when there is something to lose. The driver of the run-lppaver2 skill accepts and logs dialogs, so it can check the prompt.

### Phase 1: Run List and Showing a Run

At Michal's request, after the plan was committed (`0e8acbc`, `1c7c07d`):

- New [src/runs/](../lppaver2-frontend/src/runs/): `runs.ts` (`RunSettings`, `isUnderway`, `anyUnderway`, `newestFirst`, `settingsSummary`, `paramValuesSummary`, `formatSeconds`, `shownSteps`, `rootScopeOfSteps`, `pavingStatsFromSteps`) with its tests, `runListStore.ts` and the modal `RunList.vue`, mounted in [App.vue](../lppaver2-frontend/src/App.vue).
- [proverStore.ts](../lppaver2-frontend/src/proverLink/proverStore.ts): `RunInfo` has `seq`, `startedAt` and `settings` (which replaced `sendSteps`); `startRun` takes the settings as one argument, records the run before waiting for the connection, and does nothing while a run is underway; `isRunUnderway`; the percentages of a finished run with steps are kept in `stats`.
- [stepsStore.ts](../lppaver2-frontend/src/steps/stepsStore.ts): `showRun` and `resetView`; `stepsStats` uses `pavingStatsFromSteps`, which gives 0 instead of NaN for a box without volume, as the server does.
- [Params.vue](../lppaver2-frontend/src/Params.vue): *Run* is disabled while any run is underway (before, only while the shown run was `SolverRunning`); the status line has the run's number, the problem's name when it differs, and the *Runs* button. [problemEditorStore.ts](../lppaver2-frontend/src/problems/problemEditorStore.ts) and [ProblemEditor.vue](../lppaver2-frontend/src/problems/ProblemEditor.vue): *Use problem* is disabled during a run.
- First attempt at `resetView` chose by the number of steps; a new run with steps has none yet, so it would have got the problem preview as its root, whose box lacks the parameter values, and the watcher keeps a root once set. It now chooses by the run's settings and status.
- Added a gotcha to the run-lppaver2 skill: `tbody tr` also matches the step tree.

### Phase 2: Confirmation on Leaving

At Michal's request, after phase 1 was committed (`493400c`); Michal had tried phase 1 in the browser:

- New [leaving.ts](../lppaver2-frontend/src/runs/leaving.ts): `hasSomethingToLose` (a run, or the problem editor's `hasUnsavedEdits`) and `confirmLeaving`, which calls `preventDefault` and sets `returnValue`; with its tests. [App.vue](../lppaver2-frontend/src/App.vue) registers a `beforeunload` handler on mount and removes it on unmount.
- The run-lppaver2 driver has a `reload` command and logs each dialog's type, so that a `beforeunload` prompt shows as `dialog accepted (beforeunload): `.

## Verification

- Plan: none needed, only notes changed. The plan's claims about the code were checked by reading it.
- Phase 1: `npm run typecheck`, `npm run test:unit -- --run` (27 tests, 13 new) and `npx prettier --check src` pass. In the browser, with the run-lppaver2 driver against Michal's own server (left running) and a Vite server started and stopped for the check, with screenshots checked by eye: *Runs (0)* disabled on a fresh page; three runs of circleEps (with steps; without steps; eps 0.2 and 2 threads) listed newest first with their settings, steps ("no steps" for #2) and percentages; *Show* on #1 and #2 switches the step tree, paving and status line, and #2 shows its problem; during a run, *Run*, *Show* (tooltip "Wait for the run to finish") and *Use problem* (same tooltip) are disabled. With ellipse as the run bar's problem, showing the circleEps run #1 gives "#1 circleEps (eps = 0.1)", and focusing one of its steps fetched its evaluation info. No console errors except the known favicon 404. circleEps is decided by linear pruning, so a smaller max box size did not lengthen the run; the checks during the run ran while the status was still *Running*, in the half second before the publisher reported the end.
- Phase 2: `npm run typecheck`, `npm run test:unit -- --run` (31 tests, 4 new) and `npx prettier --check src` pass. In the browser, with the driver against Michal's server and a Vite server started and stopped for the check: a reload after choosing and using circleEps, without a run, did not ask; after a run it asked (`dialog accepted (beforeunload)`), and the reloaded page had *Runs (0)*; after editing the formula text without using it, it asked; on the reloaded page, after a click, it did not ask. No console errors except the favicon 404.

## Open Threads

- Michal agreed to the recommendations for R1, R2, R4, R8 and R9; with R3 and the scope, they are recorded in [D5](../docs/decisions.md#d5). Phase 1 is implemented, tried by Michal and committed. Phase 2, the confirmation on leaving, is implemented and committed; with it, #6 is complete apart from merging the branch.
- R5 and R6 in [run-memory.md](../docs/run-memory.md#decisions-needed) wait until #13 is taken up. R5 adds `-T` to the server's RTS options, on the line recorded in [D3](../docs/decisions.md#d3).
- Michal created [#14](https://github.com/michalkonecny/LPPaver2/issues/14), *Abort a long run*, in the backlog. It is linked from the notes; [run-memory.md](../docs/run-memory.md) has a note on how it could work, since #13 depends on it for removing a running run.
- At Michal's request, `run-manager` was merged straight into `main` (no pull request) and pushed on 2026-12-05. Since no PR said `Closes #6`, #6 was closed by hand and moved to *Done*; the plan lists it under *Recently finished*.
- Checked the GitHub project at Michal's request: the only change since the notes were last synced is the new [#15](https://github.com/michalkonecny/LPPaver2/issues/15), *Export problems in SMT*, in the backlog. Added it to the plan's upcoming work and to the later ideas of [problem-editor.md](../docs/problem-editor.md), where the removal of unused nodes now points to #13 instead of #6. No issue has a *Priority* yet (F2).
- `isRunUnderway` counts `RequestSent` as underway. If the server never answers a run request, for example because it went down, *Run* and switching stay disabled until the page is reloaded. Aborting a run ([#14](https://github.com/michalkonecny/LPPaver2/issues/14)) may want to handle this case too.
