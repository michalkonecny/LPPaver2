# Run Bar Layout

- Date: 2026-12-05
- Directed by: Michal
- Agent: Claude Code, Claude Opus 5.5
- Branch: `ui-header-layout`, from `problem-editor`

## Goal

Michal: at his default resolution the header of the UI (the run bar) did not fit its space and looked untidy. Plan an improvement; he then agreed to the plan's recommendations: take the header out of the grid, keep the solver settings visible, use the small control sizes.

## What Was Done

Causes found (screenshots at 1920×1080, 1700×900 and 1400×850 with `circleEps` run): the run bar was grid row 1 of 8, `(window height − 140) / 8` px tall, so it had a scrollbar below about 1080 px of window height (93 px of 112 needed at 900, 87 of 136 at 850), and the height was read only once; its controls were one non-wrapping flex row, so labels broke word by word; `w-auto` number inputs were about 225 px wide; parameters stacked vertically.

- [App.vue](../lppaver2-frontend/src/App.vue): the run bar is a `<header>` above the `GridLayout`, as tall as its content, with the grid items' side margin. The panels keep their layout, moved up one row, in 7 rows that share the rest of the window height: `updateRowHeight` measures the grid's top and the bottom padding of `#app`, and runs on mount, on window resize and, through a `ResizeObserver`, when the header changes height (eg when it wraps or a problem with more parameters is chosen).
- [Params.vue](../lppaver2-frontend/src/Params.vue): small text and controls; two wrapping groups, the problem with its parameters (side by side), and the solver settings with *Show steps* and *Run*, which grows to fill its row so that *Run* stays at the right. Labels do not break; number inputs have fixed widths (5 em, *Threads* 4 em). The run status has its own line with a minimum height, says "Choose a problem…" or "Not run yet" when there is nothing to show, truncates a long failure message with the full text in a tooltip, and hides the step statistics of a failed run.

Michal then found the gap between "Run finished" and "in" too wide: it was the flex gap between two spans. The status is now one text, `runProgressText` in Params.vue, eg "Run finished in 0.02 s (CPU 0.02 s)", with the timing's tooltip on the whole text. The other items of the status line are still separate spans, so the line's `textContent` (and the driver's `text` output) runs them together, eg "(CPU 0.02 s)123 step(s)"; on screen the gaps are there.

A first version kept *Run* in a group of its own; with three parameters at 1700 px it wrapped to a row by itself, so it was merged with the settings.

## Verification

- `npm run typecheck`, `npm run test:unit -- --run` (14 tests) and Prettier pass.
- Screenshots at 1920×1080, 1700×900, 1400×850 and 1100×800, before a problem is chosen, after running `circleEps`, and with a problem of three parameters, checked by eye; the scratch script measured the header and the grid. The header is 72 px (one row of controls) at 1700 and 1920 wide, 107 px (two rows) at 1400 or with three parameters at 1700, 142 px at 1100; the grid always ends 42 px above the window's bottom (the `#app` padding and the grid margin), and the page does not scroll. After `setViewportSize` to 1200×700 and 1900×1000, the rows were recomputed. Measurements taken within about 200 ms of a change can catch grid-layout's height animation.
- The driver flow in the run-lppaver2 skill passes unchanged.

## Open Threads

- Committed on `ui-header-layout`; to be merged after `problem-editor`, on which it is stacked.
