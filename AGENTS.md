# Agent Guide for LPPaver2

LPPaver2 is a branch-and-prune solver for bounded, quantifier-free, non-linear real constraints, written by Michal Konecny and Junaid Rasheed as a hobby project. A paper on the algorithm and its benchmark performance is in preparation. See [docs/background.md](docs/background.md) for the history and [docs/project-plan.md](docs/project-plan.md) for the architecture and current work.

## How We Work

Michal and Junaid make the key decisions and supply the research ideas.
Agents implement them, propose options when a decision is needed, and keep the notes up to date so that the next session, whether human or agent, can continue where this one stopped.

The notes in this repo are the shared memory of the project.
Anything Michal or Junaid would need to know belongs in them, not only in an agent's private memory or in a chat transcript.

## Start of a Session

Read, in this order:

1. [docs/project-plan.md](docs/project-plan.md), for the architecture, the current work and what comes next.
1. [docs/follow-up-register.md](docs/follow-up-register.md), for open items and decisions waiting on Michal or Junaid.
1. The *In progress* items of the GitHub project [LPPaver2 development](https://github.com/users/michalkonecny/projects/3), and the issue for the current task if it has one.
1. The two or three most recent notes in [working-memory-agents/](working-memory-agents/), and any note for the current branch.
1. The topic notes relevant to the task, listed in [docs/README.md](docs/README.md).
1. The entries of [docs/decisions.md](docs/decisions.md) that touch the task.

Then check `git status` and the current branch.

## Who Decides What

Agents may decide on their own:

- the internal structure of code, naming and refactorings that do not change results;
- new or improved tests;
- performance changes that do not change what the solver computes;
- the wording and organisation of the notes;
- changes to the GitHub project ["LPPaver2 development"](https://github.com/users/michalkonecny/projects/3) to keep it in sync with the repo, as described in [docs/notes-workflow.md](docs/notes-workflow.md#github-project).

Agents must propose and wait for Michal or Junaid before:

- changing what the solver computes or guarantees, such as pruning semantics, rounding directions, give-up rules or the handling of parameters;
- adding a new pruning, relaxation or splitting method;
- changing the client–server protocol in a way that an older frontend or server would not understand;
- changing a dependency pin, or changing the dependency repos simplex-method, branch-and-prune or aern2;
- deleting tests or weakening their assertions;
- anything about the paper: claims, benchmark selection, reported numbers;
- changing the direction in the project plan, or a recorded decision (keeping the plan's lists of issues in sync with the GitHub project is fine);
- raising a PR for a dependency repository.

When asking, give the options with their trade-offs and a recommendation.
If Michal or Junaid is not available in the session, add the question to [docs/follow-up-register.md](docs/follow-up-register.md#needs-decision) and continue with work that does not depend on it.
When in doubt, ask.

## Reliability First

The point of LPPaver2 is that its answers can be trusted.
Never trade soundness for speed.
A change that touches rounding, interval or affine enclosures, linearisations or the exactness of linear programming needs a test showing that feasible points are still retained, in the style of [test/LPPaver2/SimplexPruneSpec.hs](test/LPPaver2/SimplexPruneSpec.hs).

## Build and Test

The development tools come either from (WSL) Ubuntu apt and ghcup, or from the Nix flake ([flake.nix](flake.nix)), loaded by direnv ([.envrc](.envrc)) or `nix develop`.

Solver and server (Haskell, Stack):

- `stack build` builds the library, the server and the tests.
- `stack test` runs the Hspec test suite in [test/](test/).
- `stack exec lppaver2-server` starts the server, which listens for websocket connections on `ws://127.0.0.1:9160`.
- To try the frontend in a browser, an agent can drive it headless with the line-command driver of the Claude Code skill [run-lppaver2](.claude/skills/run-lppaver2/SKILL.md), which also lists how to start and stop everything.
- `node e2e/problemEditor.mjs`, with the server running, checks the server's problem-editor requests end to end ([e2e/](e2e/); needs Node 22 or later). The server has no test suite of its own.

Frontend (Vue 3, in [lppaver2-frontend/](lppaver2-frontend/)):

- `npm install`, then `npm run dev` to serve the frontend; it connects to the server at `ws://localhost:9160`.
- `npm run test:unit -- --run` runs the unit tests once.
- `npm run typecheck` and `npm run format`.

## Code Conventions

- Haskell modules use `RebindableSyntax` with `MixedTypesNumPrelude` from mixed-types-num; see `default-extensions` in [package.yaml](package.yaml). `LPPaver2.cabal` is generated from `package.yaml` by Stack.
- Frontend conventions are in [lppaver2-frontend/AGENTS.md](lppaver2-frontend/AGENTS.md).
- Commit messages follow the existing style `type(scope): summary`, for example `fix(pruning): ...` or `chore(deps): ...`.

## Git

- `origin` is `michalkonecny/LPPaver2`, whose `main` is the shared main branch. `junaid-fork` is `rasheedja/LPPaver2`.
- Work on a branch, not on `main`. Create it without tracking `origin/main`, for example `git switch --no-track -c <branch> origin/main`, and push it with `-u` to a branch of its own: VS Code's *Sync Changes* pushes a branch to whatever it tracks, which once put a commit straight onto `main`.
- Do not commit, push, open pull requests or merge unless asked to.
- A pull request that completes an issue says `Closes #<n>` in its description, so that merging it closes the issue and moves it to *Done* in the project.

## Notes and the Definition of Done

Follow [docs/notes-workflow.md](docs/notes-workflow.md).
In short, before calling a non-trivial task done:

1. Update the code.
1. Run the relevant verification, or record why it was not run.
1. Add an entry to [CHANGELOG.md](CHANGELOG.md) for any change a user or developer would notice.
1. Update the other notes that the change affects, or decide explicitly that none are affected.
1. Write or update the session's working-memory note.
1. If the task has an issue, update its status in the GitHub project.
1. Check `git status --short` so that the commit scope is clear.
