# Showing a Run Sets the Run Bar

- Date: 2026-12-19
- Directed by: Michal
- Agent: Claude Code, Claude Opus 5.5
- Branch: `run-manager-restore`, from `main` at `5fd6ea6`
- Previous note: [2026-12-05-michal-run-manager.md](2026-12-05-michal-run-manager.md)

## Goal

Michal: after *Show* on a run in the run list, the run bar should change to how it was for that run, which is more intuitive. This reverses R4 of [D5](../docs/decisions.md#d5).

## Decisions

Asked with options; Michal chose:

- The problem editor's texts follow the shown run's problem, but edits that have not been used are kept (no confirmation needed, nothing lost). The alternatives were replacing them after a confirmation, or leaving the editor alone.
- Reopen [#6](https://github.com/michalkonecny/LPPaver2/issues/6) rather than open a new issue. Reopened with a comment and moved back to *In progress* on the board.

Recorded as [D6](../docs/decisions.md#d6); D5 and R4 in [run-manager.md](../docs/run-manager.md) say they are replaced in part.

## What Was Done

- [problems.ts](../lppaver2-frontend/src/problems/problems.ts): `ChosenProblem` (name, problem, parameter definitions, editor texts), moved from `CurrentProblem` in the problem editor store.
- [proverStore.ts](../lppaver2-frontend/src/proverLink/proverStore.ts): `RunInfo` has `paramSpecs` and `texts`; `startRun` takes the `ChosenProblem`.
- New [runBarStore.ts](../lppaver2-frontend/src/runs/runBarStore.ts): the run bar's parameter values and settings, moved out of [Params.vue](../lppaver2-frontend/src/Params.vue), with `settings`, `paramValues`, `resetParams` and `restore`.
- [problemEditorStore.ts](../lppaver2-frontend/src/problems/problemEditorStore.ts): `useProblem` now resets the parameters, the run id and the view itself; the watcher on `currentProblem` in Params.vue is gone, since it would also have fired when a run's problem is restored. New `restoreProblem`, which loads the run's texts unless there are unused edits.
- [runListStore.ts](../lppaver2-frontend/src/runs/runListStore.ts): `show` shows the run and restores the run bar and the editor; [RunList.vue](../lppaver2-frontend/src/runs/RunList.vue) calls it. The stores are arranged so that none imports another in a cycle: the run list store imports the others, and nothing imports it but components.
- Params.vue: the status line no longer names the shown run's problem (`currentRunOtherProblem` removed), since after this change it is always the run bar's.
- New [showRun.spec.ts](../lppaver2-frontend/src/runs/__tests__/showRun.spec.ts), store tests with a real Pinia and `proverWS` mocked (it connects on import).
- [vitest.config.ts](../lppaver2-frontend/vitest.config.ts): the first test to import Pinia failed with `localStorage.getItem is not a function`. Node 25 has its own `localStorage`, which has no methods without `--localstorage-file` and hides jsdom's; `@vue/devtools-kit` reads it on import. The config passes `--no-experimental-webstorage` to the test workers when Node knows the flag (22.4 and later); `package.json` still allows Node 20, which does not.
- At Michal's request, the shown run's row gets a *Show* button once the run bar differs from the run, and keeps the "shown" badge otherwise: `sameSetup` in [runs.ts](../lppaver2-frontend/src/runs/runs.ts) compares the problem's name and hashes, the parameter values and the settings, and `runBarMatchesShownRun` in the run list store applies it. Unused editor edits do not count. Comparing the settings as sent (`runBarStore.settings`) means that settings the run did not use, such as the number of terms under IA or simplex AA's checkbox under IA, do not count either.
- Notes: [D6](../docs/decisions.md#d6), [run-manager.md](../docs/run-manager.md) (new section, phase 4, R4 marked), [project-plan.md](../docs/project-plan.md) (#6 back under *Current work*), [CHANGELOG.md](../CHANGELOG.md).

## Verification

- `npm run typecheck`, `npm run test:unit -- --run` (41 tests, 10 new) and `npx prettier --check src vitest.config.ts` pass.
- In the browser, with the run-lppaver2 driver against Michal's own server (left running) and a Vite server started and stopped for the check: run #1 circleEps with eps 0.2, IA, 2 threads, with steps; run #2 ellipse, AA with simplex AA, 1 thread, without steps. *Show* #1 set the run bar to circleEps, eps 0.2, IA, simplex AA off, 2 threads, *Show steps* on, the editor to circleEps's name and texts, and the view to run #1's 59 steps (screenshot checked by eye). After an unused edit in the editor, *Show* #2 set the run bar to ellipse, AA, simplex AA on, 1 thread, *Show steps* off, and kept the editor's name and edited text. No console errors except the favicon 404.
- Showing the shown run again: after a run of circleEps, its row had "shown"; after changing eps to 0.4, it had *Show* with the tooltip, which set eps back to 0.1, the run's value, and the row had "shown" again. No console errors except the favicon 404.

## Open Threads

- Committed as `4e50bf8` on `run-manager-restore`, and on `main` by accident: the branch was created with `git checkout -b run-manager-restore origin/main`, which made `origin/main` its upstream, and VS Code's *Sync Changes* then pushed the commit to `main` (16:50:11, eleven seconds after the commit). Michal chose to keep it on `main`; #6 was closed by hand and is *Done* on the board, and the plan lists it under *Recently finished*. To avoid this, [AGENTS.md](../AGENTS.md#git) now says to create branches with `--no-track`.
- Run #2's status line showed "Todo: -0.00%", a rounding artefact in the server's percentages for runs without steps; it predates this change.
