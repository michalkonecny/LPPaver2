# Run Manager

Plan for issue [#6](https://github.com/michalkonecny/LPPaver2/issues/6): listing the solver runs of the session and switching between them. The issue asks for:

- a list of completed runs;
- selecting a run to show, but not while a run is underway;
- a confirmation before the UI's tab or window is closed or reloaded.

Removing runs and showing their memory use were split off into [#13](https://github.com/michalkonecny/LPPaver2/issues/13), planned in [run-memory.md](run-memory.md). Aborting a run is a separate issue, [#14](https://github.com/michalkonecny/LPPaver2/issues/14).

*Status: planned 2026-12-05 by an agent from the code. Michal narrowed the scope, decided R3 and agreed to the recommendations for R1, R2, R4, R8 and R9 on 2026-12-05. The design decisions are recorded in [D5](decisions.md#d5). Phase 1 is implemented and committed; Michal tried it in the browser on 2026-12-05. Phase 2 is implemented and committed. Merged into `main` on 2026-12-05. On 2026-12-19 Michal reopened #6 so that showing a run also sets the run bar ([D6](decisions.md#d6), replacing R4); this is phase 4, on `main` since 2026-12-19 (`4e50bf8`), and #6 is closed again.*

## Findings from the Current Code

These shape the plan:

1. **Runs last only as long as the connection.** `newConnectionState` in [Connection.hs](../server/Connection.hs) creates a fresh `ServerState` for each websocket connection. A page reload aborts the running solvers and drops every run, both on the server and in the frontend. The run list therefore covers only the current page session ([R1](#decisions)), and closing or reloading the tab loses it, which is why a confirmation is wanted.
1. **The frontend already keeps every run.** `runs` in [proverStore.ts](../lppaver2-frontend/src/proverLink/proverStore.ts) holds each run with its steps, timing, stats and the evaluation info fetched so far. `currentRunId` selects the run that is shown, and [stepsStore.ts](../lppaver2-frontend/src/steps/stepsStore.ts) follows it. The server keeps every run's steps and evaluation info too, so an older run's steps can still be focused and their evaluation info fetched. Showing an older run therefore needs mainly a list to choose from, plus resetting the steps view: `rootProblem` is set from the first step only while it is null, and a run without steps has no steps to set it from.
1. **A run does not record its settings.** The frontend's `RunInfo` records the problem's name, the problem, the parameter values and `sendSteps`. It does not record the arithmetic, the pruning switches, the give-up accuracy or the number of threads. The list needs these to tell runs apart. `startRun` has them all, so this is a frontend-only change.
1. ***Run* is disabled only while the shown run is running.** Once switching is impossible during a run ([R3](#decisions)), the shown run is always the running one, so this rule already means that only one run can be underway at a time. That is just as well: `RunTiming.cpuSeconds` is the CPU time of the whole server process, so runs at the same time would distort each other's CPU times.
1. **Choosing a problem also switches the view.** *Use problem* in the problem editor sets `currentProblem`, and the watcher in [Params.vue](../lppaver2-frontend/src/Params.vue) then calls `resetRunId` and shows the new problem's preview. During a run, this moves the view away from the running run, and re-enables *Run* ([R9](#decisions)).
1. **There is no confirmation on leaving.** Nothing handles `beforeunload`. A handler that calls `event.preventDefault()` makes the browser ask before the page is closed, reloaded or navigated away from. The browser shows its own fixed text; a custom message is ignored by current browsers. It asks only if the user has interacted with the page, which is always so once a run has been started. The same prompt appears when Vite's dev server does a full reload after an edit, which matters for [R8](#decisions).

None of this changes what the solver computes, or the client–server protocol.

## Proposed Design

All in the frontend.

### Recording Runs

`RunInfo` in [proverStore.ts](../lppaver2-frontend/src/proverLink/proverStore.ts) gains:

- `settings`: the arithmetic, the pruning switches, the give-up accuracy and the number of threads, as sent in the `RunSolverRequest`;
- `seq`: a number shown as `#3`, counted from 1 in each page session;
- `startedAt`: the clock time when the run was started.

The store also gets `isRunUnderway`, true while any run's status is `RequestSent` or `SolverRunning`, and `showRun(runId)`.

*As implemented:* the settings are the type `RunSettings` in [runs.ts](../lppaver2-frontend/src/runs/runs.ts), which also holds the summaries and the other pure helpers, and `startRun` takes them as one argument. `showRun` is in [stepsStore.ts](../lppaver2-frontend/src/steps/stepsStore.ts), because it resets the steps view. A run with steps keeps its percentages in `stats` when it finishes (`pavingStatsFromSteps`), so that the list can show them without recomputing; before, only the shown run's percentages were known, computed from its steps. A run without steps, or one that failed to start, shows its problem also when it is started, not only when it is shown again; before, the view was empty. The status line shows a step count and percentages only for a run, no longer for the preview of a problem that has not been run.

### Run List

- A *Runs* button in the run status line, with the number of runs, opens the run list: a Bootstrap modal mounted outside the grid, like the problem editor ([R2](#decisions)).
- The list is a table, newest first, with one run per row:
  - `#`, the problem's name and its parameter values, and a short summary of the settings, such as "AA p100 t10 · linear, AD · 0.01 · 4 threads";
  - the status, the start time, the wall and CPU times, and the number of steps (or "no steps");
  - the inner, outer, given-up and todo percentages;
  - a *Show* button. The shown run's row is highlighted and has no *Show* button.
- The list can be opened during a run, and the running run's row is updated as the run progresses. The *Show* buttons are then disabled, with the tooltip "Wait for the run to finish". Clicking a row does nothing else, so that a stray click cannot switch the view.

### Showing a Run

- `showRun` resets the steps view and sets `currentRunId`. For a run with steps, the step tree and the paving show its steps. For a run without steps, the view shows the problem, as `previewProblem` does, and the status line shows the run's stats.
- `showRun` does nothing while a run is underway, so that no other caller can switch during a run either.
- The status line describes the shown run and starts with its number, such as "#3". When the shown run's problem is not the run bar's problem, the status line also gives the problem's name.
- Showing a run does not change the run bar's problem, parameters or settings ([R4](#decisions)). The settings that produced the shown run are in the list. *Replaced by [D6](decisions.md#d6); see [Showing a Run Sets the Run Bar](#showing-a-run-sets-the-run-bar).*
- A new run becomes the shown run, as now.
- During a run, *Use problem* in the problem editor is disabled, with the tooltip "Wait for the run to finish". The editor can still be opened, edited and validated ([R9](#decisions)).

### Confirmation on Leaving

- A `beforeunload` handler, registered in [App.vue](../lppaver2-frontend/src/App.vue) when it is mounted, calls `event.preventDefault()` (and sets `returnValue` for older browsers) when there is something to lose ([R8](#decisions)). The browser then asks, in its own words, whether to leave the page.
- Whether there is something to lose is a small function of the stores, so that it can be unit-tested.

*As implemented:* `hasSomethingToLose` and `confirmLeaving` in [leaving.ts](../lppaver2-frontend/src/runs/leaving.ts). There is something to lose when the session has a run, or when the problem editor's `hasUnsavedEdits` is true, that is when its texts differ from the example or problem last loaded or used and are not empty. Choosing an example and using it, without a run, does not ask.

### Showing a Run Sets the Run Bar

Added on 2026-12-19 ([D6](decisions.md#d6)):

- *Show* sets the run bar to the shown run's problem, parameter values, arithmetic, pruning switches, max box size, threads and *Show steps*. The view stays on the shown run.
- The problem editor's name and texts change to the run's problem, unless the editor holds edits that have not been used; those are kept, so nothing is lost and nothing is asked.
- Since the run bar's problem is then always the shown run's, the status line no longer names the problem.
- The shown run's row keeps the "shown" badge while the run bar is as the run was started. Once the problem, a parameter value or a setting has changed, the row has a *Show* button instead (tooltip "Set the run bar back to this run"), at Michal's request. Unused edits in the problem editor do not count, since *Show* keeps them anyway, and neither do settings the run did not use, such as the number of terms under interval arithmetic.

*As implemented:* each run also records its problem's parameter definitions and editor texts (`paramSpecs` and `texts` in `RunInfo`). The run bar's parameter values and settings moved from [Params.vue](../lppaver2-frontend/src/Params.vue) into a store, [runBarStore.ts](../lppaver2-frontend/src/runs/runBarStore.ts), with `restore`. *Use problem* now resets the parameters and shows the problem's preview itself, in `useProblem`, instead of through a watcher on `currentProblem`, so that restoring a run's problem with `restoreProblem` leaves the view alone. `show` in [runListStore.ts](../lppaver2-frontend/src/runs/runListStore.ts) does all of this, and `runBarMatchesShownRun` there, using `sameSetup` in [runs.ts](../lppaver2-frontend/src/runs/runs.ts), decides between the badge and the button. The precision and the maximum number of terms, which the run bar does not show, are restored too; restoring interval arithmetic keeps the last number of terms.

## Tests

- **Frontend unit tests**: the settings summary, the ordering of the list, `isRunUnderway`, `showRun` refusing to switch during a run, and the condition for the leaving confirmation. For D6, store tests with a real Pinia in [showRun.spec.ts](../lppaver2-frontend/src/runs/__tests__/showRun.spec.ts): restoring the run bar, keeping unused editor edits, *Use problem* resetting the parameters and the view, and nothing changing during a run.
- **In the browser**, with the [run-lppaver2](../.claude/skills/run-lppaver2/SKILL.md) driver:
  - make two runs with different settings and switch between them; the step tree, the paving, the status line and a focused step's evaluation info should follow;
  - show a run without steps;
  - start a long run and check that *Show* and *Use problem* are disabled until it finishes;
  - reload the page. The driver accepts dialogs and logs them as `dialog accepted:`, so the log shows whether the confirmation appeared, both with runs and on a fresh page.
  - Check the console for errors.

## Phases

1. **Recording runs and the run list**: `settings`, `seq` and `startedAt`, the modal with *Show*, the status line, and the rules for switching during a run. *Implemented on 2026-12-05.*
1. **Confirmation on leaving.** Small and independent; it could also go first. *Implemented on 2026-12-05.*
1. **Notes**: [CHANGELOG.md](../CHANGELOG.md), kept up to date with each phase; the decision entry [D5](decisions.md#d5) is done. When the branch is merged, #6 moves to *Recently finished* in the [project plan](project-plan.md).
1. **Showing a run sets the run bar** ([D6](decisions.md#d6)), after #6 was reopened. *Implemented on 2026-12-19.*

## Decisions

Decided by Michal on 2026-12-05 and recorded in [D5](decisions.md#d5):

- *Scope.* Removing runs and memory figures moved to [#13](https://github.com/michalkonecny/LPPaver2/issues/13) ([run-memory.md](run-memory.md)); aborting a run is [#14](https://github.com/michalkonecny/LPPaver2/issues/14).
- **R1** *Lifetime of runs.* Runs stay per connection: the list covers the current page session and a reload clears it, with the confirmation on leaving as a guard. (Alternative: a server-wide state that survives reloads and serves several tabs. That is a larger change, and it reverses the deliberate behaviour of aborting runs when the client disconnects.)
- **R2** *Where the list lives.* A modal opened from the status line, like the problem editor, because the grid's seven rows are already full. (Alternatives: a new grid panel, always visible; or a dropdown of runs in the status line.)
- **R3** *Switching during a run.* It is impossible to switch to another run while a run is underway. Hence only one run can be underway at a time (finding 4).
- **R4** *What showing a run does.* It changes only what is shown, not the run bar's problem, parameters or settings. (Alternative: also load them into the run bar; a *Use these settings* action could come later.) *Replaced on 2026-12-19 by [D6](decisions.md#d6): showing a run also sets the run bar.*
- **R8** *When to ask before leaving.* Only when there is something to lose: at least one run, or edits in the problem editor that have not been used. (Alternative: always ask, which would also prompt on a fresh page and on Vite's dev-server reloads.)
- **R9** *Choosing a problem during a run.* *Use problem* in the editor is disabled while a run is underway. (Alternative: allow it, keeping the running run in view until it finishes.)

## Later

- Once a run can be aborted ([#14](https://github.com/michalkonecny/LPPaver2/issues/14)), the tooltip of the disabled *Show* and *Use problem* buttons can say so: "Wait for the run to finish, or stop it".
- Comparing two runs side by side.
- Keeping runs across reloads, or saving them to files, which could also serve the benchmark reports of [#4](https://github.com/michalkonecny/LPPaver2/issues/4).
