# Notes Workflow

This repo keeps layered notes so that a future session, human or agent, can recover both the big picture and the latest working state quickly.

The notes cover this repo and those aspects of the dependency repos owned by Michal or Junaid that matter here: simplex-method, branch-and-prune and aern2.

Agents start from [AGENTS.md](../AGENTS.md); humans can start from [README.md](README.md), the index of this folder.

## Layers

| Layer | Files | Owned by | Changes |
|---|---|---|---|
| Direction | [project-plan.md](project-plan.md), [decisions.md](decisions.md), [ideas.md](ideas.md) | Michal and Junaid; agents draft | Rarely |
| Record | [CHANGELOG.md](../CHANGELOG.md), [follow-up-register.md](follow-up-register.md) | Agents, reviewed by humans | With every task |
| Topic notes | `docs/{topic}.md` | Agents, reviewed by humans | When a topic's decisions or workflows change |
| Working memory | [working-memory-agents/](../working-memory-agents/) | Agents | Every session |
| Work items | GitHub project [LPPaver2 development](https://github.com/users/michalkonecny/projects/3) | Michal and Junaid; agents keep the status in sync | When work starts or finishes |

### Direction

[project-plan.md](project-plan.md) holds the vision, the architecture, the current work and the upcoming work.
Update it when a phase starts, ends or changes order, or when a major component (solver, server, frontend or a dependency) changes status.

[decisions.md](decisions.md) records decisions made by Michal or Junaid, with the reason and the alternatives considered, so that agents can cite them instead of reopening them.
It covers the solver, its algorithms, architecture and dependencies, and the adoption of or significant changes to the way of working; smaller changes to the conventions in this file are just edits here.
An agent may draft an entry, but it only counts once Michal or Junaid has confirmed it.

[ideas.md](ideas.md) collects research ideas that are not yet planned work.
When an idea is taken up, it moves into the project plan.

### Record

[CHANGELOG.md](../CHANGELOG.md) records each notable change.
Until LPPaver2 has releases, changes go under dated headings, newest first, with a contents list at the top, because without releases a dated log is easier to navigate than one long "Unreleased" section.
Add an entry for any change that a user of the solver or a developer of LPPaver2 would notice.

[follow-up-register.md](follow-up-register.md) is the single checklist of items that need circling back to: questions waiting for Michal or Junaid, small pieces of work that are ready for an agent, and items blocked on something else.
Larger units of work are GitHub issues instead (see [GitHub Project](#github-project)).
Each item has a short entry with a status and the trigger for coming back to it.
Richer context belongs in the topic notes, linked from the entry.

### Topic Notes

Files: `docs/{topic}.md`, listed in [README.md](README.md).

A topic note is a reference document for one area, such as pruning, the server protocol, benchmarks or dependencies.
It holds that area's durable decisions, its repeatable workflows and its open questions.
It is not a session diary.

Create or update a topic note when:

- a design choice in the area is made, changed or deferred, for example how a relaxation is built or which comparisons a pruning method uses;
- the client–server protocol changes;
- a dependency is repinned, or a change in a dependency repo is needed or merged;
- a benchmark is added, or its results change;
- a procedure, such as running the benchmarks, becomes repeatable enough that someone else could follow it.

### Working Memory

Directory: [working-memory-agents/](../working-memory-agents/), committed to git.

One note per session or task, named `YYYY-MM-DD-{who}-{slug}.md`, where `{who}` is `michal` or `junaid`, whoever directed the session.
The notes are committed because Michal and Junaid work from separate forks: either of them, or their agents, can then continue the other's work.
The date and name keep notes from Michal's and Junaid's sessions from colliding when the forks are merged.
The template is in [working-memory-agents/README.md](../working-memory-agents/README.md).

Use working memory for context that helps the next session continue but is too transient for the durable notes: what was tried, what failed, run results, temporary paths, and why something was done today.
Do not put secrets in it.

## GitHub Project

The private GitHub project [LPPaver2 development](https://github.com/users/michalkonecny/projects/3) tracks the larger units of work, as issues in `michalkonecny/LPPaver2`.
Each issue states the goal and, where useful, its own definition of done.
The project's *Status* field (*Backlog*, *In progress*, *In review*, *Done*) is the authoritative state of each item; its *Priority* field can hold the order of the upcoming work.

The project and the notes divide the work as follows:

- An issue in the project is a unit of work and its status.
- [project-plan.md](project-plan.md) gives the narrative: why the current and upcoming work matters and how it fits together. It links to the issues rather than repeating them.
- [follow-up-register.md](follow-up-register.md) holds questions and small items that do not need an issue. When an item grows into a unit of work, it becomes an issue and the register entry links to it.
- [CHANGELOG.md](../CHANGELOG.md) entries mention the issue they belong to, if any.

Agents keep the project in sync with the repo (see [AGENTS.md](../AGENTS.md#who-decides-what)):

- When work on an issue starts, its status becomes *In progress*; when its pull request is open, *In review*.
- A pull request that completes an issue says `Closes #<n>`, so that merging it closes the issue and moves it to *Done*.
- A branch merged without a pull request puts `Closes #<n>` in its merge commit's message, which closes the issue when the commit reaches `main`; otherwise the issue is closed by hand.
- The current and upcoming work in [project-plan.md](project-plan.md) lists the same issues as the project's *In progress* and *Backlog* items.
- New issues are created by Michal or Junaid, or by an agent when asked to.

Reading or changing the project needs `gh` with the `project` scope (`gh auth refresh -s project`) and access to the private project.

## Reading Order

At the start of a session, read:

1. [project-plan.md](project-plan.md);
1. [follow-up-register.md](follow-up-register.md);
1. the *In progress* items of the [GitHub project](#github-project), and the issue for the task if it has one;
1. the two or three most recent working-memory notes, and any note for the current branch;
1. the relevant topic notes;
1. the relevant entries of [decisions.md](decisions.md).

## Links

The notes are read both in common Markdown viewers (GitHub, VS Code preview, Obsidian) and by agents, so links must work in all of them:

- Use standard relative links with the file extension, such as `[decisions](decisions.md#d3)` or `[SimplexPrune.hs](../src/LPPaver2/SimplexPrune.hs)`. Do not use wiki links (`[[...]]`) or absolute paths.
- Link to a heading only when its anchor is the same in every viewer. Headings that are a date (`### 2026-11-28`), a month (`## 2026-11`) or an identifier (`## D3`) are safe; headings with punctuation are not.
- Prefer naming a function to linking a line number, since line numbers change.
- When a new note is added, list it in [README.md](README.md).

## Definition of Done

For any non-trivial task, before saying it is done:

1. Update the code.
1. Run the relevant verification, or record why it was not run.
1. Add an entry to [CHANGELOG.md](../CHANGELOG.md) for any change a user or developer would notice.
1. Update the other affected notes, or decide explicitly that none are needed because the change is self-evident and local.
1. Write or update the session's working-memory note.
1. If the task has an issue, update its status in the [GitHub project](#github-project).
1. Check `git status --short` so that the commit scope is clear.
