# Working Memory

Dated session notes, mainly for agents: what was tried, what failed, run results, temporary paths, and why something was done today.
Durable information belongs in the notes in [docs/](../docs/README.md) instead. See [notes-workflow.md](../docs/notes-workflow.md#working-memory).

The notes are committed so that Michal and Junaid, working from separate forks, can continue each other's work (see [notes-workflow.md](../docs/notes-workflow.md#working-memory)). Never put secrets in them.

## Naming

`YYYY-MM-DD-{who}-{slug}.md`, where `{who}` is `michal` or `junaid`, whoever directed the session, and `{slug}` names the task in a few words, for example `2026-11-28-michal-notes-workflow.md`.
A task that spans several days can keep updating one note, or start a new note that links to the previous one.

## Template

```markdown
# Short Title

- Date: 2026-11-28
- Directed by: Michal
- Agent: tool and model
- Branch: branch-name

## Goal

What was asked for, in a sentence or two.

## What Was Done

The changes made, with links to the files or commits.

## Verification

What was run and its result, or why nothing was run.

## Open Threads

What is unfinished or uncertain, and what the next session should do first.
Items that need a decision also go into the follow-up register.
```
