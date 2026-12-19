# Project Plan

Living roadmap for LPPaver2 and the related dependencies managed by its authors. It changes more slowly than the session notes in [working-memory-agents/](../working-memory-agents/); what has already been done is logged in [CHANGELOG.md](../CHANGELOG.md).

## Vision

LPPaver2 aims to be a branch-and-prune numerical solver with many key aspects shared with dReal, RealPaver, and PolyPaver. (See also [background.md](background.md).)

LPPaver2 targets QF bounded non-linear numerical problems.

The main feature of LPPaver2 is reliable simplex pruning via exact linear programming and interval-based safe linear relaxations of non-linear formulas.

The two goals are:

1. a modular, reliable and flexible solver;
1. a scientific paper on the LPPaver2 algorithm and its performance on benchmark problems.

## Architecture

*Draft by an agent from the code on 2026-11-28; to be checked by Junaid.*

LPPaver2 has three parts: the solver library ([src/LPPaver2/](../src/LPPaver2/)), a websocket server that runs it ([server/](../server/)), and a Vue frontend for starting and exploring runs ([lppaver2-frontend/](../lppaver2-frontend/)).

### Solver Library

From the bottom up:

1. **Constraints and boxes**, in [RealConstraints/](../src/LPPaver2/RealConstraints/).
   [Expr.hs](../src/LPPaver2/RealConstraints/Expr.hs) and [Form.hs](../src/LPPaver2/RealConstraints/Form.hs) represent expressions and formulas as hashed, shared DAGs kept in stores.
   [Boxes.hs](../src/LPPaver2/RealConstraints/Boxes.hs) defines boxes, including boxes with an excluded region, their volumes and splitting.
1. **Evaluation**: [Eval.hs](../src/LPPaver2/RealConstraints/Eval.hs) evaluates expressions over a box and formulas to Kleenean values, in either interval arithmetic (`MPBall`) or affine arithmetic (`MPAffine`), selected by `EvalArithmetic` in [EvalArith.hs](../src/LPPaver2/RealConstraints/EvalArith.hs).
   [IntervalAD.hs](../src/LPPaver2/RealConstraints/IntervalAD.hs) provides interval automatic differentiation.
1. **Linear relaxations**: [Linearisation.hs](../src/LPPaver2/Linearisation.hs) builds safe linear relaxations of comparisons from three sources, `exactRelaxation`, `affineRelaxations` and `adCornerRelaxations`, combined by `relaxComparisonWith`.
1. **Pruning**:
   [LinearPrune.hs](../src/LPPaver2/LinearPrune.hs) tightens variable bounds using comparisons that are exactly linear.
   [SimplexPrune.hs](../src/LPPaver2/SimplexPrune.hs) tightens the box by exact (rational) linear programming over the relaxations, using the two-phase solver from simplex-method.
1. **Branch and prune**: [BranchAndPrune.hs](../src/LPPaver2/BranchAndPrune.hs) instantiates the generic algorithm from the branch-and-prune library (`lppBranchAndPrune`).
   `LPPPruningMethod` chooses the evaluation arithmetic and switches linear, AA simplex and AD simplex pruning on or off; `LPPBPParams` sets the number of threads and the give-up accuracy.
1. **Problems and export**: [ExampleProblems.hs](../src/LPPaver2/ExampleProblems.hs) holds the example problems, some with parameters; [Export.hs](../src/LPPaver2/Export.hs) converts problems and results to JSON.

### Server

[runServer.hs](../server/runServer.hs) accepts websocket connections on `127.0.0.1:9160`.
Each request is handled in its own thread; [server/Requests/](../server/Requests/) defines the request types (example problems, running the solver, formula nodes, evaluation info), and [ServerState.hs](../server/ServerState.hs) keeps the runs, their steps and the shared expression, formula and box stores.
A publisher thread pushes state changes, such as new solver steps, to the client.

### Frontend

A Vue 3 app using Pinia and Plotly.
[proverLink/](../lppaver2-frontend/src/proverLink/) talks to the server; [steps/](../lppaver2-frontend/src/steps/) shows the tree of solver steps; [paving2D/](../lppaver2-frontend/src/paving2D/) plots pavings; [formulaExpPlot/](../lppaver2-frontend/src/formulaExpPlot/) and [formulas/](../lppaver2-frontend/src/formulas/) display formulas and their values on a box.

### Dependencies Owned by the Authors

Pinned in [stack.yaml](../stack.yaml):

| Dependency | Used for | Owner | Pin |
|---|---|---|---|
| branch-and-prune | generic branch-and-prune algorithm | Michal | `michalkonecny/branch-and-prune` at `c77f581` |
| simplex-method | exact two-phase simplex solver | Junaid | `rasheedja/simplex-method` at `03b1e35` |
| aern2 (`aern2-affarith`) | affine arithmetic | Michal | `michalkonecny/aern2` at `c507b29` |
| aern2-mp, mixed-types-num | interval arithmetic, numeric Prelude | Michal | Hackage `0.2.16.1`, `0.6.2` |

## Current Work

Current and upcoming work are tracked as issues in the GitHub project [LPPaver2 development](https://github.com/users/michalkonecny/projects/3); this section and the next give the context and link to them (see [notes-workflow.md](notes-workflow.md#github-project)).

- Nothing is in progress; the next piece of work is to be chosen from the backlog below ([F2](follow-up-register.md#needs-decision)).

Recently finished, from December 2026 (see [CHANGELOG.md](../CHANGELOG.md#2026-12)):

- Managing solver runs in the frontend: listing the runs of the session and switching between them, but not during a run, with showing a run also setting the run bar, and asking before the tab is closed or reloaded ([#6](https://github.com/michalkonecny/LPPaver2/issues/6)): plan in [run-manager.md](run-manager.md), design decisions [D5](decisions.md#d5) and [D6](decisions.md#d6).
- Keeping project management and notes in the repo, with guidance for agents ([#11](https://github.com/michalkonecny/LPPaver2/issues/11)): [notes-workflow.md](notes-workflow.md), [AGENTS.md](../AGENTS.md).
- A problem and formula editor in the frontend ([#8](https://github.com/michalkonecny/LPPaver2/issues/8)): [problem-editor.md](problem-editor.md), design decision [D4](decisions.md#d4).

Recently finished, from November 2026 (see [CHANGELOG.md](../CHANGELOG.md#2026-11)):

- Making solver runs fast enough to explore and measure: run timing, the option to run without recording steps ([#3](https://github.com/michalkonecny/LPPaver2/issues/3)), and less contention in the server.
- Settling the pruning methods and their relaxations: separate switches for linear, AA simplex and AD simplex pruning ([D1](decisions.md#d1), [D2](decisions.md#d2)).

## Upcoming Work

The backlog of the GitHub project. *The order is not yet decided (see [F2](follow-up-register.md#needs-decision)).*

- Benchmark problems, and a way to run them and report the results ([#4](https://github.com/michalkonecny/LPPaver2/issues/4)).
- A paper or technical report on LPPaver2 ([#5](https://github.com/michalkonecny/LPPaver2/issues/5)), written in the private repo [michalkonecny/lppaver-paper](https://github.com/michalkonecny/lppaver-paper); its open questions are in [F3](follow-up-register.md#needs-decision).
- Removing past runs to save memory, and showing the memory use of each run ([#13](https://github.com/michalkonecny/LPPaver2/issues/13)), split from #6: draft design in [run-memory.md](run-memory.md).
- Aborting a long run with a *Stop* button: each solver thread stops when it has finished its current step ([#14](https://github.com/michalkonecny/LPPaver2/issues/14)).
- Easy installation and deployment: a Docker image and user documentation ([#7](https://github.com/michalkonecny/LPPaver2/issues/7)).
- Importing compatible SMT problems ([#9](https://github.com/michalkonecny/LPPaver2/issues/9)).
- Exporting the current validated problem to an SMT file ([#15](https://github.com/michalkonecny/LPPaver2/issues/15)).
