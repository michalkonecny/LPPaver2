# Follow-Up Register

The single checklist of questions and small items to come back to. Each item has an identifier, who it is waiting for and the trigger for coming back to it.
Larger units of work are issues in the GitHub project instead (see [notes-workflow.md](notes-workflow.md#github-project)).
Richer context belongs in the linked notes. See [notes-workflow.md](notes-workflow.md#record).

When an item is closed, tick it, move it to [Closed](#closed) with the date, and record the outcome where it belongs: [CHANGELOG.md](../CHANGELOG.md) for a change, [decisions.md](decisions.md) for a decision.
New items take the next free number; if two forks add the same number, renumber the later one when merging.

## Needs Decision

Questions for Michal or Junaid. Agents add these instead of deciding themselves (see [AGENTS.md](../AGENTS.md#who-decides-what)).

- [ ] **F1** Review the draft notes workflow: [AGENTS.md](../AGENTS.md), especially *Who decides what*, and [notes-workflow.md](notes-workflow.md). When Junaid agrees, record the adoption of the notes workflow as a decision in [decisions.md](decisions.md); this completes [#11](https://github.com/michalkonecny/LPPaver2/issues/11).
  *Who:* Michal, then Junaid. *Trigger:* before merging the `agentic-notes-flow` branch.
- [ ] **F2** Decide the order of the upcoming work, for example with the *Priority* field of the [GitHub project](https://github.com/users/michalkonecny/projects/3), and check *Current work*.
  *Who:* Michal and Junaid. *Trigger:* F1. → [project-plan.md](project-plan.md#upcoming-work)
- [ ] **F3** The paper ([#5](https://github.com/michalkonecny/LPPaver2/issues/5), repo [michalkonecny/lppaver-paper](https://github.com/michalkonecny/lppaver-paper)): target venue and timeline, the benchmark problems, and which solver configurations and other solvers to compare.
  *Who:* Michal and Junaid. *Trigger:* before F8 goes beyond the example problems.
- [ ] **F4** Does Junaid use an agent tool other than Claude Code? [AGENTS.md](../AGENTS.md) is written to be tool-neutral, with `CLAUDE.md` only importing it; check that Junaid's tool reads it.
  *Who:* Junaid. *Trigger:* Junaid's first session after the merge.
- [ ] **F5** Redis and webdis are in the dev shell in [flake.nix](../flake.nix), but nothing in the repo uses them any more. Remove them?
  *Who:* Junaid. *Trigger:* next change to `flake.nix`.
- [ ] **F6** [stack.yaml](../stack.yaml) pins branch-and-prune with an SSH URL (`git@github.com:...`), while the other git dependencies use `github:` (HTTPS). A machine without a GitHub SSH key, such as a cloud agent, cannot build. Switch to `github:`, unless the repo needs to stay private?
  *Who:* Michal. *Trigger:* first build on a machine without SSH keys.
- [ ] **F7** Should [CHANGELOG.md](../CHANGELOG.md#before-2026-10-04) be backfilled from the git history before 2026-10-04 (since 2025-07-12), or left as it is?
  *Who:* Michal. *Trigger:* none; low priority.
- [ ] **F14** Pull requests [#1](https://github.com/michalkonecny/LPPaver2/pull/1) and [#2](https://github.com/michalkonecny/LPPaver2/pull/2) are still open, although their commits are already in `main`; they target intermediate branches, so GitHub did not close them. Close them?
  *Who:* Michal. *Trigger:* none; housekeeping.
- [ ] **F15** The GitHub project [LPPaver2 development](https://github.com/users/michalkonecny/projects/3) is private. Does Junaid have access to it, and does Junaid's `gh` have the `project` scope?
  *Who:* Junaid. *Trigger:* Junaid's first session after the merge, with F4.

## Ready for an Agent

Work an agent can start without a further decision.

- [ ] **F8** Start the topic note `docs/benchmarks.md`, as groundwork for [#4](https://github.com/michalkonecny/LPPaver2/issues/4): the example problems in [ExampleProblems.hs](../src/LPPaver2/ExampleProblems.hs), how to run them, and a results table recording the commit, machine, thread count and solver configuration of each run. The timings in [CHANGELOG.md](../CHANGELOG.md#2026-11-28) do not yet say which machine they come from. Paper benchmarks wait for F3.
- [ ] **F9** Start the topic note `docs/pruning.md`: linear pruning, AA and AD simplex pruning, the relaxation sources and the decisions behind them ([D1](decisions.md#d1), [D2](decisions.md#d2)), from [LinearPrune.hs](../src/LPPaver2/LinearPrune.hs), [Linearisation.hs](../src/LPPaver2/Linearisation.hs) and [SimplexPrune.hs](../src/LPPaver2/SimplexPrune.hs).
- [ ] **F10** Start the topic note `docs/server-protocol.md`: the requests and responses in [server/Requests/](../server/Requests/) and their counterparts in [lppaver2-frontend/src/proverLink/](../lppaver2-frontend/src/proverLink/).
- [ ] **F11** Start the topic note `docs/dependencies.md`: for simplex-method, branch-and-prune and aern2, the current pin, why it is pinned there, who owns the repo, and any pending upstream change.
- [ ] **F12** [package.yaml](../package.yaml) gives `github: "michalkonecny/branch-and-prune"` as the package's repository; it should probably be `michalkonecny/LPPaver2`.
- [ ] **F13** After F1, add a `/wrap-up` skill that walks through the [Definition of Done](notes-workflow.md#definition-of-done) at the end of a session.

## Waiting

Items blocked on something outside the project.

None.

## Closed

None yet.
