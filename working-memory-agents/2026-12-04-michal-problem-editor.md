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

## Verification

None needed: only notes changed.

## Open Threads

- Michal agreed to P1–P4 and P6 as recommended. For P5 he chose to identify a run's problem by its hashes rather than keep a problem registry on the server. These choices are recorded in [D4](../docs/decisions.md#d4), and the plan was updated: copy out only the reachable nodes for a run, check for hash collisions on validation, and report an unknown hash as a run error.
- Phase 1 (parser, printer, tests) can start.
- Move #8 to *In progress* in the GitHub project once implementation starts.
