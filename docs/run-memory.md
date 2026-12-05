# Removing Runs and Memory Figures

Plan for issue [#13](https://github.com/michalkonecny/LPPaver2/issues/13): removing past runs to save memory, and showing the approximate memory use of each run.
It builds on the run list of [#6](https://github.com/michalkonecny/LPPaver2/issues/6), planned in [run-manager.md](run-manager.md).

*Status: draft design, 2026-12-05, by an agent from the code. It was split from the plan for #6 at Michal's request; the decisions R5 and R6 are waiting for him. The issue is in the backlog.*

## Findings from the Current Code

These shape the plan:

1. **Nothing is ever removed.** The frontend keeps every run in `runs` in [proverStore.ts](../lppaver2-frontend/src/proverLink/proverStore.ts). Each `RunInfo` in [ServerState.hs](../server/ServerState.hs) keeps all its steps and an `EvaluatedForm` for each progress step. An `EvaluatedFormR` in [Eval.hs](../src/LPPaver2/RealConstraints/Eval.hs) holds the step's formula and a value for each of its expression nodes, as an `MPBall` or an `MPAffine` with its error terms. This is probably most of a run's memory on the server, but it has not been measured.
1. **A run's boxes and nodes go into the shared stores.** `addNewSteps` adds each step's boxes and formula nodes to the connection's `boxes`, `exprs` and `forms`. The same stores hold the example problems and the validated problems. Deleting a `RunInfo` frees the run's steps and evaluation info, but not its boxes and nodes. The frontend's `boxes`, `exprs` and `forms` work the same way.
1. **The frontend learns about nodes from differences between states.** The `KeepGettingFormulaNodes` handler in [FormulaNodes.hs](../server/Requests/FormulaNodes.hs) sends `newState minus oldState` once per publisher round, and the publisher coalesces the changes made between rounds. Suppose a node is removed and then added back between two rounds, for example when a run is removed and the same problem is run again at once. The node is then in both states, so it is never sent again. A client that had already deleted the node on a separate removal message would be left without it. Removals must therefore go through the same handler, computed as `oldState minus newState`, so that the client's copy follows exactly the states that the handler has seen. Boxes are different: each status update carries the boxes of its own steps (`getStepBoxes`, which includes the problems' scopes), whatever the store holds, so the frontend can drop boxes without help from the server.
1. **A run cannot be stopped on its own.** A run ends when it finishes or when the connection closes, through `shouldAbort = abortWhen isConnectionClosed` in [RunSolver.hs](../server/Requests/RunSolver.hs). Aborting a run is [#14](https://github.com/michalkonecny/LPPaver2/issues/14): the solver is to stop once each solver thread has finished its current step, which is how `shouldAbort` already works on a disconnect. A stop flag for each run, checked by `shouldAbort` alongside the connection, would serve. A run without steps has no `AbortStep` to show that it was stopped, so its final status update would need a field saying so. Until then, only runs that are not underway can be removed.
1. **There are no memory figures.** The server is started without the RTS option `-T`, so `GHC.Stats.getRTSStats` is not available. The `-with-rtsopts` line that would gain `-T` is the one recorded in [D3](decisions.md#d3).

None of this changes what the solver computes. The risk to watch is the clean-up of the stores: if it removes a node or box that is still needed, a later run of that problem fails with the existing *Run failed* message, and the frontend's `getBox` throws. The tests below target exactly this.

## Proposed Design

### Removing Runs

Server and frontend.

- **New request `RequestRemoveRuns`** `{runIds}`, answered by **`ResponseRunsRemoved`** `{runIds}`, which lists the runs actually removed. A run that is underway is skipped, and unknown ids are ignored. Runs that failed to start are known only to the frontend.
- **Cleaning up the stores**, in the same `modifyState` as the removal ([R6](#decisions-needed)). The server keeps the boxes and nodes reachable from these roots:
  - *pinned problems*: the example problems and every validated problem. These are small, and keeping them means that the frontend can still run any problem it holds;
  - each remaining run's steps (their problems and pavings) and the forms of its evaluation info.

  Everything else is dropped. A pure function in [Stores.hs](../src/LPPaver2/RealConstraints/Stores.hs) restricts the stores to what is reachable from the roots. `ServerState` gains the set of pinned problems, added to by `GetExampleProblems` and `addProblemChecked`. The cost is one pass over the remaining runs, once per removal.
- **`NewFormulaNodesResponse`** gains `removedExprs` and `removedForms`: the hashes in the old state but not in the new state (finding 3). The frontend deletes them. An older frontend ignores the fields and keeps more nodes than it needs, which does no harm.
- **Frontend.** The run list gets a *Remove* button on each row except the running run's, checkboxes with *Remove selected*, and *Remove all but the shown run*. On `ResponseRunsRemoved`, the frontend deletes the runs from `runs`, together with their pending evaluation info requests. If the shown run was removed, the view shows the current problem's preview instead. The frontend then drops the boxes that no remaining run, example problem, validation or current problem refers to. It waits for the response before deleting anything, so that it never holds less than the server.
- `GetEvalInfo` for a removed run already answers `null`.

### Memory Figures

Server and frontend.

- Add `-T` to the server's `-with-rtsopts` ([R5](#decisions-needed)). Its cost is small: it only keeps GC statistics.
- **New request `RequestGetRunsMemory`**, answered by **`ResponseRunsMemory`**. The response gives the server's heap figures from `getRTSStats` (live bytes at the last major GC, and the memory in use) and, for each run, its counts (steps, evaluation infos, expression values, and boxes and nodes reachable from its steps) and `approxBytes`.
- `approxBytes` is the counts multiplied by sizes per item. The sizes are measured once, on real runs, from the change in live bytes after a major GC when a run is removed; this is the first task of this part. Counting is cheap. An exact size, from walking the heap (for example with the package ghc-datasize), would need a new dependency and would be slow on large runs.
- Nodes shared between runs count towards each of them, so the figures per run may add up to more than the total. The run list shows them in a column labelled "approx.", with the server's total above the table.
- The frontend asks for the figures when the run list opens, after a removal, and when *Refresh* is pressed.
- The browser's own memory is not measured, because the API for it is non-standard and works only in Chrome. The number of steps stands in for it.

## Tests

- **Store clean-up** (hspec, in [StoresSpec.hs](../test/LPPaver2/RealConstraints/StoresSpec.hs)): everything reachable from the roots is kept, and everything else is dropped. A pinned problem survives the removal of every run. After a run is removed, a run of a pinned problem still resolves through `formFromStores`.
- **Frontend unit tests**: which boxes the frontend keeps after a removal.
- **End to end**: a new script `e2e/runManager.mjs`, in the style of [e2e/problemEditor.mjs](../e2e/problemEditor.mjs). It runs a problem, removes the run and checks the removed nodes in the node subscription. It also checks that the same problem runs again, and that evaluation info for the removed run is `null`. A further check removes a run and reruns its problem at once, then checks that the client still has every node of the new run's steps (finding 3). It also checks that the memory figures arrive, and that the live bytes drop after a large run is removed.
- **In the browser**, with the [run-lppaver2](../.claude/skills/run-lppaver2/SKILL.md) driver: remove the shown run and another run, check that the view and the list follow, and check the console for errors.

## Phases

1. **Removing runs**: the store clean-up in the library with its tests, the request on the server, node removals in the subscription, the frontend, and `e2e/runManager.mjs`.
1. **Memory figures**: `-T`, the measurement of the sizes per item (recorded in the session note), the request, and the memory column and total in the list.
1. **Notes**: [CHANGELOG.md](../CHANGELOG.md), a decision entry for R5 and R6, and the protocol changes in the server protocol note ([F10](follow-up-register.md#ready-for-an-agent)) if it exists by then.

## Decisions Needed

Recommendations first. (R1–R4, R8 and R9 are in [run-manager.md](run-manager.md#decisions) and [D5](decisions.md#d5). R7, stopping a run, was dropped from this plan: aborting runs is [#14](https://github.com/michalkonecny/LPPaver2/issues/14).)

- **R5** *Memory figures.* Recommended: counts times measured sizes per item, plus the server's heap figures, which needs `-T` in the server's RTS options (the line of [D3](decisions.md#d3)). Alternatives: exact sizes from the package ghc-datasize, a new dependency that is slow on large runs; or no bytes, only the counts.
- **R6** *Freeing a run's boxes and nodes.* Recommended: clean up the shared stores on removal, keeping the pinned problems and what the remaining runs reach, with node removals sent through the node subscription. Alternative: a store for each run on the server and in the frontend. That frees memory without a clean-up pass, but every lookup of a box or node then needs the run, which touches most of the frontend's views.

## Later

- Removing a run that is underway, once runs can be aborted ([#14](https://github.com/michalkonecny/LPPaver2/issues/14)).
- Unpinning validated problems that are no longer used anywhere.
- For each run, how much memory removing it would free, counting only what no other run shares.
