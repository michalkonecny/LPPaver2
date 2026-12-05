// A line-command driver for the LPPaver2 frontend in headless Chrome, via playwright-core.
// Reads one command per line from stdin, so it works with a heredoc or under tmux.
//
//   node .claude/skills/run-lppaver2/driver.mjs <<'EOF'
//   nav http://localhost:5173
//   wait role=button[name="Problem…"]
//   shot start
//   EOF
//
// Selectors are Playwright selectors: CSS (#problemFormulaText), text=..., role=button[name="..."].
// In fill and select, the selector ends at the first space outside quotes and brackets.
// Environment: CHROME (browser executable, default: the first of google-chrome, chromium,
// chromium-browser on PATH), SHOTS (screenshot folder, default /tmp/lppaver2-shots).
// When commands are piped in (a heredoc), the first failure saves <SHOTS>/error.png and stops the driver;
// at a terminal (eg under tmux) it carries on. Exits with 1 if a command failed.
// Dialogs (confirm, beforeunload) are accepted and logged with their type.
import { execSync } from 'node:child_process';
import { mkdirSync } from 'node:fs';
import { createInterface } from 'node:readline';
import { chromium } from 'playwright-core';

const HELP = `commands:
  nav <url>                 open a page
  reload                    reload the page
  wait <selector> [ms]      wait until visible (default 30000 ms)
  gone <selector> [ms]      wait until removed or hidden
  click <selector>          click
  fill <selector> <text>    replace the text of an input or textarea; \\n in <text> is a newline
  select <selector> <value> choose an option of a <select>
  press <key>               press a key in the focused element, eg Escape or Control+Enter
  text <selector>           print the text of the first match
  value <selector>          print the value of an input or textarea
  count <selector>          print the number of matches
  eval <js>                 evaluate a JavaScript expression in the page and print the result
  shot <name>               save a screenshot as <SHOTS>/<name>.png
  console                   print the console errors so far
  sleep <ms>                wait
  help                      this text
  quit                      close the browser and exit`;

function findChrome() {
  if (process.env.CHROME) return process.env.CHROME;
  for (const name of ['google-chrome', 'chromium', 'chromium-browser']) {
    try {
      return execSync(`command -v ${name}`, { encoding: 'utf8' }).trim();
    } catch {
      // try the next one
    }
  }
  throw new Error('no Chrome or Chromium found; set CHROME to its path');
}

const shots = process.env.SHOTS ?? '/tmp/lppaver2-shots';
mkdirSync(shots, { recursive: true });

const browser = await chromium.launch({
  executablePath: findChrome(),
  headless: true,
  args: ['--no-sandbox'],
});
const page = await (
  await browser.newContext({ viewport: { width: 1600, height: 1000 } })
).newPage();
const consoleErrors = [];
page.on('console', (m) => m.type() === 'error' && consoleErrors.push(m.text()));
page.on('pageerror', (e) => consoleErrors.push(String(e)));
page.on('dialog', async (d) => {
  console.log(`dialog accepted (${d.type()}): ${d.message()}`);
  await d.accept();
});

/**
 * Split "<selector> <rest>" at the first space that is outside quotes and brackets,
 * so that selectors such as [aria-label="Load an example"] or role=button[name="Use problem"] stay whole.
 */
function splitSelector(text) {
  let depth = 0;
  let quote = null;
  for (let i = 0; i < text.length; i++) {
    const c = text[i];
    if (quote) {
      if (c === quote) quote = null;
    } else if (c === '"' || c === "'") quote = c;
    else if (c === '[' || c === '(') depth++;
    else if (c === ']' || c === ')') depth--;
    else if (c === ' ' && depth === 0) return [text.slice(0, i), text.slice(i + 1)];
  }
  return [text, ''];
}

/** "<selector> [ms]": the whole text is the selector, except a trailing number of milliseconds */
function selectorAndTimeout(text) {
  const m = text.match(/^(.*?)(?:\s+(\d+))?$/s);
  return [m[1], Number(m[2]) || 30000];
}

const commands = {
  nav: async (url) => void (await page.goto(url)),
  reload: async () => void (await page.reload()),
  wait: async (rest) => {
    const [sel, ms] = selectorAndTimeout(rest);
    await page.locator(sel).first().waitFor({ timeout: ms });
  },
  gone: async (rest) => {
    const [sel, ms] = selectorAndTimeout(rest);
    await page.locator(sel).first().waitFor({ state: 'hidden', timeout: ms });
  },
  click: async (sel) => void (await page.locator(sel).first().click()),
  fill: async (rest) => {
    const [sel, text] = splitSelector(rest);
    await page.locator(sel).first().fill(text.replaceAll('\\n', '\n'));
  },
  select: async (rest) => {
    const [sel, value] = splitSelector(rest);
    await page.locator(sel).first().selectOption(value);
  },
  press: async (key) => void (await page.keyboard.press(key)),
  text: async (sel) =>
    console.log(
      ((await page.locator(sel).first().textContent()) ?? '').trim().replace(/\s+/g, ' '),
    ),
  value: async (sel) => console.log(JSON.stringify(await page.locator(sel).first().inputValue())),
  count: async (sel) => console.log(await page.locator(sel).count()),
  eval: async (js) => console.log(JSON.stringify(await page.evaluate(js))),
  shot: async (name) => {
    const path = `${shots}/${name}.png`;
    await page.screenshot({ path });
    console.log(`screenshot: ${path}`);
  },
  console: async () => console.log(`console errors: ${JSON.stringify(consoleErrors)}`),
  sleep: async (ms) => void (await page.waitForTimeout(Number(ms))),
  help: async () => console.log(HELP),
};

let failures = 0;
// piped commands are a script: later commands depend on earlier ones, so stop at the first failure
const stopOnFailure = !process.stdin.isTTY;
const rl = createInterface({ input: process.stdin });
for await (const raw of rl) {
  const line = raw.trim();
  if (!line || line.startsWith('#')) continue;
  const i = line.indexOf(' ');
  const [cmd, rest] = i < 0 ? [line, ''] : [line.slice(0, i), line.slice(i + 1)];
  if (cmd === 'quit') break;
  const run = commands[cmd];
  console.log(`> ${line}`);
  if (!run) {
    console.log(`ERROR: unknown command ${cmd}; try help`);
    failures++;
    continue;
  }
  try {
    await run(rest);
  } catch (e) {
    console.log(`ERROR: ${String(e.message ?? e).split('\n')[0]}`);
    failures++;
    if (stopOnFailure) {
      await page.screenshot({ path: `${shots}/error.png` });
      console.log(`stopped; screenshot: ${shots}/error.png`);
      break;
    }
  }
}
await browser.close();
process.exit(failures === 0 ? 0 : 1);
