// End-to-end check of the problem-editor protocol against a running server:
// example texts, validating problems from text, and running problems by their hashes.
//
// Usage, with the server running (stack exec lppaver2-server):
//   node e2e/problemEditor.mjs [ws://127.0.0.1:9160]
// Needs Node 22 or later, for its built-in WebSocket. Exits with 1 if a check fails.
const url = process.argv[2] ?? 'ws://127.0.0.1:9160';

function connect() {
  return new Promise((resolve, reject) => {
    const ws = new WebSocket(url);
    const queue = [];
    const waiters = [];
    ws.onmessage = (ev) => {
      const msg = JSON.parse(ev.data);
      const i = waiters.findIndex((w) => w.pred(msg));
      if (i >= 0) waiters.splice(i, 1)[0].resolve(msg);
      else queue.push(msg);
    };
    ws.onopen = () =>
      resolve({
        send: (m) => ws.send(JSON.stringify(m)),
        next: (pred, timeoutMs = 60000) =>
          new Promise((res, rej) => {
            const i = queue.findIndex(pred);
            if (i >= 0) return res(queue.splice(i, 1)[0]);
            const t = setTimeout(() => rej(new Error('timeout')), timeoutMs);
            waiters.push({ pred, resolve: (m) => (clearTimeout(t), res(m)) });
          }),
        close: () => ws.close(),
      });
    ws.onerror = reject;
  });
}

let failures = 0;
function check(name, cond, detail) {
  console.log(`${cond ? 'ok  ' : 'FAIL'} ${name}${cond ? '' : ': ' + JSON.stringify(detail)}`);
  if (!cond) failures++;
}

const c = await connect();

// example problems come with their texts
c.send({ tag: 'RequestGetExampleProblems', contents: [] });
const ex = (await c.next((m) => m.tag === 'ResponseExampleProblems')).contents;
check(
  'examples have texts',
  Object.keys(ex.texts).length === ex.problems.length,
  Object.keys(ex.texts),
);
console.log('     circleEps texts:', JSON.stringify(ex.texts.circleEps));

// invalid texts give diagnostics and no result
c.send({
  tag: 'RequestValidateProblem',
  contents: { validationId: 'v1', boxText: 'x in [0, 1]\ny in [0, 1]', formulaText: 'x <= z' },
});
const v1 = (
  await c.next((m) => m.tag === 'ResponseProblemValidated' && m.contents.validationId === 'v1')
).contents;
check('invalid: no result', v1.result === null, v1);
check(
  'invalid: undeclared z reported',
  v1.formulaDiagnostics.some((d) => d.severity === 'SeverityError' && d.message.includes('z')),
  v1.formulaDiagnostics,
);
check(
  'invalid: unused y warned',
  v1.boxDiagnostics.some((d) => d.severity === 'SeverityWarning'),
  v1.boxDiagnostics,
);
console.log('     diagnostic example:', JSON.stringify(v1.formulaDiagnostics[0]));

// valid texts give hashes, param specs and nodes
c.send({
  tag: 'RequestValidateProblem',
  contents: {
    validationId: 'v2',
    boxText: 'x in [0, 1]\ny in [0, 1]\nparam eps = 0.1 in [0, 1]',
    formulaText: 'x*x + y*y <= 1 ==> x*x + y*y <= 1 + eps',
  },
});
const v2 = (
  await c.next((m) => m.tag === 'ResponseProblemValidated' && m.contents.validationId === 'v2')
).contents;
const r = v2.result;
check('valid: result', r !== null, v2);
check(
  'valid: param spec',
  r && r.paramSpecs.length === 1 && r.paramSpecs[0].paramName === 'eps',
  r && r.paramSpecs,
);
check(
  'valid: box and nodes sent',
  r && r.boxes[r.problem.scope] && r.forms[r.problem.constraint],
  r && r.problem,
);
const circle = ex.problems.find(([n]) => n === 'circleEps')[1].problem;
check(
  'valid: same hashes as the circleEps example',
  r && r.problem.scope === circle.scope && r.problem.constraint === circle.constraint,
  { r: r && r.problem, circle },
);

const runOpts = {
  arithmetic: { tag: 'BallArithmetic', precision: 100 },
  useLinearPrune: true,
  useSimplexAA: false,
  useSimplexAD: false,
  giveUpAccuracy: 0.01,
  numberOfThreads: 1,
  sendSteps: false,
};
async function run(runId, problem, paramValues) {
  c.send({ tag: 'RequestRunSolver', contents: { runId, problem, paramValues, ...runOpts } });
  return (
    await c.next(
      (m) =>
        m.tag === 'ResponseSolverRunStatusUpdate'
        && m.contents.runId === runId
        && m.contents.status !== 'SolverRunning',
    )
  ).contents;
}

// a validated problem runs by its hashes
const run1 = await run('run-validated', r.problem, { eps: 0.1 });
check('run validated: finished', run1.status === 'SolverFinished' && run1.failure === null, run1);
console.log('     stats:', JSON.stringify(run1.stats));

// an example problem runs by its hashes
const ellipse = ex.problems.find(([n]) => n === 'ellipse')[1].problem;
const run2 = await run('run-example', ellipse, {});
check('run example: finished', run2.status === 'SolverFinished', run2);

// an unknown hash fails with a reason
const run3 = await run(
  'run-unknown',
  { scope: r.problem.scope, constraint: '12345' },
  { eps: 0.1 },
);
check(
  'run unknown hash: failed',
  run3.status === 'SolverFailed' && /does not have/.test(run3.failure),
  run3,
);
console.log('     failure:', run3.failure);

// a missing parameter value fails with a reason
const run4 = await run('run-no-param', r.problem, {});
check(
  'run missing param: failed',
  run4.status === 'SolverFailed' && /eps/.test(run4.failure),
  run4,
);
console.log('     failure:', run4.failure);

c.close();
console.log(failures === 0 ? 'ALL OK' : `${failures} FAILURE(S)`);
process.exit(failures === 0 ? 0 : 1);
