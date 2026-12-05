# Decisions

Decisions made by Michal or Junaid, so that agents and future sessions can cite them instead of reopening them.
They are decisions about the solver, its algorithms, its architecture and its dependencies, and about adopting or significantly changing the way Michal and Junaid work.
Conventions for the notes themselves are not recorded here; they are defined, with their reasons, in [notes-workflow.md](notes-workflow.md), which also describes [how this file is used](notes-workflow.md#direction).

## Index

- [D1](#d1): Separate switches for linear, AA simplex and AD simplex pruning (2026-10-31, Michal)
- [D2](#d2): Linear pruning uses only exactly linear comparisons (2026-11-13, Michal)
- [D3](#d3): The server runs without the parallel garbage collector (2026-11-14, Michal)
- [D4](#d4): Design of the problem editor (2026-12-04, Michal)

## How to Add a Decision

Append a new `## D<n>` section at the end and a line to the index above.
The heading is just the identifier so that links such as `[D3](decisions.md#d3)` work in every Markdown viewer.
An agent may draft an entry and mark it *to confirm*; it counts as a decision once Michal or Junaid confirms it, after which the mark is removed.
If two forks add the same number, renumber the later one when merging.
To reverse a decision, add a new one that says which one it replaces, and add "Replaced by D<n>" to the old one.

D1 to D3 were reconstructed by an agent from the changelog on 2026-11-28 and confirmed by Michal. The reason for D1 was given by Michal; those for D2 and D3 come from the changelog.

## D1

**Separate switches for linear, AA simplex and AD simplex pruning.** 2026-10-31, Michal.

- Decision: replace the single `useSimplex` switch with independent `useLinearPrune`, `useSimplexAA` and `useSimplexAD` switches, and stop choosing linearisations by the evaluation arithmetic. When both AA and AD simplex are on, their linearisations go into one LP.
- Why: to give users more control, and in particular to let Michal and Junaid evaluate the effect of each pruning method on the solver's performance.
- Alternative: keep one switch, with the linearisation chosen by the evaluation arithmetic.
- Source: [CHANGELOG.md, 2026-10-31](../CHANGELOG.md#2026-10-31).

## D2

**Linear pruning uses only exactly linear comparisons.** 2026-11-13, Michal.

- Decision: linear pruning no longer uses affine-arithmetic linearisations of nonlinear comparisons. AA linearisations are used only by AA simplex pruning.
- Why: the effect of linear pruning then does not depend on the evaluation arithmetic.
- Alternative: keep AA linearisations in linear pruning.
- Source: [CHANGELOG.md, 2026-11-13](../CHANGELOG.md#2026-11-13).

## D3

**The server runs without the parallel garbage collector.** 2026-11-14, Michal.

- Decision: run the server with the RTS options `-N -qg`.
- Why: on a 32-core machine the parallel collector made solver runs take about twice as long and use several times more CPU time.
- Alternative: GHC's default parallel collector.
- Source: [CHANGELOG.md, 2026-11-14](../CHANGELOG.md#2026-11-14) and the comment in [package.yaml](../package.yaml).

## D4

**Design of the problem editor.** 2026-12-04, Michal.

- Decision: for the problem editor ([#8](https://github.com/michalkonecny/LPPaver2/issues/8)), the server parses and checks the problem texts only when the user asks for validation. The syntax is infix, with ASCII and Unicode operators; a problem has one formula; parameters are declared in the box text; and `p/q` and `-c` are read as exact literals. There is no problem registry on the server: a successful validation returns the hashes of the box and formula, and a run identifies its problem by them. The parser uses megaparsec. Details are P1–P6 in [problem-editor.md](problem-editor.md#decisions).
- Why: a single grammar on the server keeps literals exact and the frontend consistent with the solver. Identifying problems by hashes matches how the frontend already refers to problems, and needs no server state beyond the existing stores.
- Alternatives: a problem registry on the server with problem ids; an SMT-LIB-like syntax; several formula fields per problem.
- Source: the review of Michal's outline, 2026-12-04, in [working-memory-agents/2026-12-04-michal-problem-editor.md](../working-memory-agents/2026-12-04-michal-problem-editor.md).
