---
name: run-lppaver2
description: Build, start, run and drive LPPaver2 (the Haskell solver, its websocket server and the Vue frontend). Use when asked to run or start the server or the frontend, try a change in the browser, take a screenshot of the UI, drive the problem editor, check the server end to end, run the tests, or call the solver library directly.
---

LPPaver2 is a Haskell solver library, a websocket server (`ws://127.0.0.1:9160`) and a Vue frontend (Vite, port 5173) that talks to it.
An agent drives the frontend with `.claude/skills/run-lppaver2/driver.mjs`, a line-command REPL over playwright-core and the installed Chrome, headless; the server alone with `e2e/problemEditor.mjs`; the library with a `runghc` script.
All paths are relative to the repository root.

## Prerequisites

Stack and GHC (via ghcup, or the Nix flake), Node 22 or later, and Google Chrome or Chromium on `PATH`.
Tested with Stack's GHC 9.6.7, Node 25 and Google Chrome 148 on WSL2 Ubuntu.
No Playwright browser download is needed: the driver uses the installed Chrome.

## Setup

```bash
stack build --test --no-run-tests
(cd lppaver2-frontend && npm install)
npm install --prefix .claude/skills/run-lppaver2
```

## Run (agent path)

First check whether a server is already running, often one Michal or Junaid started in a VS Code terminal: `lsof -iTCP:9160 -sTCP:LISTEN -P`. If so, use it and do not start or stop it (see Gotchas); otherwise start the server, then the frontend, each in the background, waiting for its port:

```bash
nohup stack exec lppaver2-server > /tmp/lppaver2-server.log 2>&1 &
timeout 60 bash -c 'until ss -ltn | grep -q :9160; do sleep 1; done'
(cd lppaver2-frontend && nohup npm run dev -- --port 5173 --strictPort > /tmp/lppaver2-vite.log 2>&1 &)
timeout 60 bash -c 'until curl -sf http://localhost:5173 >/dev/null; do sleep 1; done'
```

Drive the frontend by piping commands to the driver. This flow opens the problem editor, loads and validates an example, shows a diagnostic, uses the problem and runs it:

```bash
node .claude/skills/run-lppaver2/driver.mjs <<'EOF'
nav http://localhost:5173
wait button:has-text("Problem")
click button:has-text("Problem")
select [aria-label="Load an example problem"] circleEps
click button:has-text("Validate")
wait text=As read by the prover
shot editor-valid
fill #problemFormulaText x * x + z <= 1
press Control+Enter
wait text=z is not declared in the box
text [aria-live=polite]
shot editor-errors
select [aria-label="Load an example problem"] circleEps
click button:has-text("Validate")
wait text=As read by the prover
click button:has-text("Use problem")
gone .modal
click button:has-text("Run")
wait text=Run finished 120000
text text=Run finished >> ..
shot run-finished
console
EOF
```

Screenshots go to `/tmp/lppaver2-shots/` (set `SHOTS` to change it); look at them.
The driver prints each command and `ERROR: ...` for a failed one. With piped commands it stops at the first failure and saves `error.png`; at a terminal it carries on. It exits with 1 if a command failed.
Run `echo help | node .claude/skills/run-lppaver2/driver.mjs` for all its commands: `nav`, `reload`, `wait`, `gone`, `click`, `fill`, `select`, `press`, `text`, `value`, `count`, `eval`, `shot`, `console`, `sleep`.
Selectors are Playwright's: CSS, `text=...`, `button:has-text("...")` (a case-insensitive substring). In `fill` and `select`, the selector ends at the first space outside quotes and brackets.
For step-by-step work, run the driver under tmux and `send-keys` one command at a time.

Check the server alone, without a browser (needs only the server running):

```bash
node e2e/problemEditor.mjs
```

It prints `ok` or `FAIL` for each check and `ALL OK` at the end.

Stop what you started: the frontend always, the server only if you started it:

```bash
fuser -k 5173/tcp
fuser -k 9160/tcp
```

## Direct invocation (library)

Call library code from a script, against the library `stack build` installed:

```bash
cat > /tmp/PrintExamples.hs <<'EOF'
{-# LANGUAGE OverloadedRecordDot #-}
import qualified Data.Text.IO as TIO
import LPPaver2.ExampleProblems
import LPPaver2.ProblemText.Print
import BranchAndPrune.BranchAndPrune (Problem (..))
main :: IO ()
main = mapM_ (\(n, p) -> putStrLn ("== " ++ n) >> TIO.putStr (printBox p.problem.scope p.paramSpecs) >> TIO.putStrLn (printForm p.problem.constraint)) exampleProblemsList
EOF
stack exec -- runghc -XGHC2021 -XDuplicateRecordFields /tmp/PrintExamples.hs
```

To ask GHCi how the DSL builds something, load the library and pipe the commands (the session uses the library's `RebindableSyntax` with `MixedTypesNumPrelude`):

```bash
stack ghci LPPaver2:lib --ghci-options="-ignore-dot-ghci" <<'EOF'
:m + *LPPaver2.RealConstraints.Form
let x = exprVar "x" :: Expr
let y = exprVar "y" :: Expr
show (not (x <= y))
EOF
```

## Run (human path)

`stack exec lppaver2-server` in one terminal and `npm run dev` in `lppaver2-frontend/` in another, then open http://localhost:5173. Ctrl-C stops each.

## Test

```bash
stack test
(cd lppaver2-frontend && npm run typecheck && npm run test:unit -- --run)
```

To run some Haskell specs only, after a build that succeeded, match on their describe path (the module name without `Spec`), here with 2000 QuickCheck cases:

```bash
stack build --test --no-run-tests && stack exec -- $(stack path --dist-dir)/build/LPPaver2-test/LPPaver2-test -m ProblemText.Print -a 2000
```

## Gotchas

- **The server on 9160 may be a person's own.** Check its parent before stopping it: `ps -o pid,ppid,etime,cmd -p $(lsof -tiTCP:9160 -sTCP:LISTEN)`, then `ps -o cmd -p <ppid>`. If the parent is a VS Code terminal (`shellIntegration-bash.sh`), leave it running and drive the frontend against it. Validating and running problems only adds to its in-memory stores.
- **Stopping a background task does not always stop the server.** Killing the shell that ran `stack exec lppaver2-server` can leave `lppaver2-server` running and holding the port; `fuser -k 9160/tcp` stops the process itself.
- **The frontend always connects to `ws://localhost:9160`** (hard-coded in `lppaver2-frontend/src/proverLink/proverWS.ts`), so the server must be on that port. Without `--strictPort`, Vite silently moves to another port if 5173 is taken, and the driver's `nav` goes to the wrong place.
- **Do not select buttons by role and name.** `role=button[name="Problem…"]` matches nothing: the Bootstrap icon in the button is a CSS `::before` glyph (U+F4CA), which Chrome counts in the accessible name. Use `button:has-text("Problem")`.
- **Waiting.** The page holds a websocket open, so "network idle" never comes; always `wait` for the element you need.
- **One console error is expected:** a 404 that none of the page's own requests produce, most likely Chrome's automatic request for `/favicon.ico` (the favicon link in `index.html` is commented out). Any other console error is real.
- **The server keeps everything in memory.** After it restarts, the frontend's current problem refers to hashes the server no longer has, and *Run* reports "Run failed: the server does not have the problem's ..."; validate the problem again in the editor.
- **`--ghci-options` apply to every module.** Passing `-XNoRebindableSyntax` (or `-XImplicitPrelude`) to `stack ghci LPPaver2:lib` breaks loading the library itself (errors in `Eval.hs`). For code written in ordinary Haskell, use the `runghc` script above instead.
- **A stale test binary.** Running the test binary directly after a build that failed runs the old binary, so a `-m` pattern for a new spec matches `0 examples`. Use `&&` after the build, as above.
- **The step tree is made of tables.** A selector such as `tbody tr` also matches the step tree's rows; scope selectors for a modal's table with `.modal`, eg `.modal tbody tr`. The run list's rows carry `data-run-seq`, eg `click [data-run-seq="1"] button` shows run #1.
- **Dialogs.** Loading an example over edited texts asks for confirmation, and leaving the page asks when there are runs or unused edits. The driver accepts every dialog and prints `dialog accepted (<type>): <message>`; a `beforeunload` dialog has an empty message. The driver's `reload` shows it, but Chrome asks only after the page has had a click, so click something (eg `click header`) before checking that a reload does *not* ask.

## Troubleshooting

- **`npx playwright` fails with "npx canceled due to missing packages"**, or there is no `chromium-cli`: neither is needed; run the `npm install --prefix .claude/skills/run-lppaver2` setup step and use the driver, which launches the installed Chrome.
- **`Error: no Chrome or Chromium found`** from the driver: set `CHROME` to the browser executable.
