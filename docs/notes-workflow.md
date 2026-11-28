# Notes Workflow

This repo uses layered notes so future sessions can recover both the big picture and the latest working state quickly.

The notes here cover this repo as well as some aspects of dependency repos that Michal or Junaid own, namely: simplex-method, branch-and-prune, aern2.

## Layers

### Project Plan

Files: `docs/project-plan.md`, `docs/done.md`

Use for durable roadmap context: phases, layer boundaries, major sequencing decisions, and known temporary compromises that affect how the project is developed.

Update when:

- a project phase starts, ends, or changes order;
- Michal and/or Junaid make a decision about how the wider build should proceed;
- a major layer such as the prover, its frontend, or one of the major dependencies moves to a new status.

### Topic Notes

File path patterns:

- `docs/{topic}.md`

Use for durable decisions and repeatable workflows inside one layer.
These should not be noisy session diaries; they should remain useful as reference documents.

Create/update when:

- a deferred/open decision is introduced, closed, or moves category/status;
- a mapping, import rule, review workflow, or data-shape decision changes;
- a script gains a new supported mode or expected output;
- a domain-review process becomes repeatable enough that someone else could run it.

`docs/follow-up-register.md` is the single checklist-style control surface for items that need circling back to after an initial pass.
Keep richer context in the topic docs, but make sure the register has a concise entry with a status and trigger.

### Working Memory

Directory: `working-memory-agents/`

Use for dated, agent-facing session notes.
This is the right place for local run summaries, temporary paths, one-off decisions, and "why this was done today" context that helps a future agent continue the work.
Do not put secrets here.

Working memory is primarily for future agents and local continuity, not for sharing generated files with people.

Update when:

- local generated artefacts matter but are gitignored;
- a temporary/dev-only step is run;
- counts, smoke-test results, or reviewer selections are useful for continuity;
- there is a detail that is too transient for the durable docs but too useful to lose.

## Definition Of Done

For any non-trivial task, before saying it is done:

1. Update code.
1. Run the relevant verification or record why it was not run.
1. Update the appropriate note layer or explicitly decide no note update is needed because the change is self-evident and local.
1. Check `git status --short` so the commit scope is clear.
