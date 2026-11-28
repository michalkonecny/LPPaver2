# Notes Workflow Draft

- Date: 2026-11-28
- Directed by: Michal
- Agent: Claude Code (Claude Opus 5.5)
- Branch: `agentic-notes-flow`

## Goal

Turn Michal's first draft of the notes workflow (adapted from the env-mon project) into a working setup for agent-assisted development, in which Michal and Junaid make the decisions and agents implement them and keep the notes. Michal asked for a draft to review, covering:

1. a root agent guide;
1. a rewrite of the notes workflow for LPPaver2;
1. the missing note files;
1. a draft of the architecture and current work.

## What Was Done

- Added [AGENTS.md](../AGENTS.md) (reading order, who decides what, build and test commands, conventions, git) and a [CLAUDE.md](../CLAUDE.md) that imports it.
- Rewrote [docs/notes-workflow.md](../docs/notes-workflow.md): removed env-mon wording, added the layer table, reading order, link rules and the updated Definition of Done.
- Reorganised [CHANGELOG.md](../CHANGELOG.md) under dated headings with a contents list. The dates are those of the commits that last changed each changelog line (`git blame`); the simplex-method `03b1e35` entry is attributed to its original commit `9d6ed08` rather than the later rewording `e918faa`.
- Added [docs/README.md](../docs/README.md), [docs/decisions.md](../docs/decisions.md), [docs/ideas.md](../docs/ideas.md), [docs/follow-up-register.md](../docs/follow-up-register.md) and this folder.
- Drafted *Architecture* and *Current work* in [docs/project-plan.md](../docs/project-plan.md) from the module structure and git history.
- After Michal's review: moved the dated log into `CHANGELOG.md`; kept only solver decisions in [decisions.md](../docs/decisions.md), with the notes conventions and their reasons in notes-workflow.md.
- Michal allowed agents to keep the GitHub project [LPPaver2 development](https://github.com/users/michalkonecny/projects/3) in sync. Added the [GitHub Project](../docs/notes-workflow.md#github-project) section, linked *Current work* and *Upcoming work* to its issues, and referenced issues [#3](https://github.com/michalkonecny/LPPaver2/issues/3) and [#11](https://github.com/michalkonecny/LPPaver2/issues/11) in the changelog. This work is issue #11, which is *In progress* in the project; nothing on the board needed changing.

## Verification

Documentation only, so no build or tests were run.
All relative links and heading anchors in the notes were checked by a script against GitHub's anchor rules.

## Open Threads

- Committed as `a72b9b4` and opened as draft pull request [#12](https://github.com/michalkonecny/LPPaver2/pull/12), which closes #11 when merged. Issue #11 moves to *In review* when the pull request is marked ready.
- PR #12 also contains Michal's "Show steps" commit `5a53f6d`, because it is on Michal's local `main` but not yet on `origin/main`.
- Waiting for Junaid's review ([F1](../docs/follow-up-register.md#needs-decision)), and for Junaid's answers to F4 and F15. Problems noticed along the way are F5, F6, F12 and F14.
- The next steps after the review are the topic notes F8 to F11.
