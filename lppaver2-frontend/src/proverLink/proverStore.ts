import { defineStore } from 'pinia';
import { computed, reactive, readonly, ref, watch, type DeepReadonly, type Ref } from 'vue';
import _ from 'lodash';
import type { Box, BoxHash } from '@/boxes/boxes';
import type { EvalInfo } from '@/formulas/evalInfo';
import { exprHashToExpr, type Expr, type ExprF, type ExprHash } from '@/formulas/exprs';
import { formHashToForm, type Form, type FormF, type FormHash } from '@/formulas/forms';
import {
  problemToProblemHash,
  type ChosenProblem,
  type Problem,
  type ProblemHash,
} from '@/problems/problems';
import type { EditorTexts } from '@/problems/problemTexts';
import { isUnderway, pavingStatsFromSteps, rootScopeOfSteps, type RunSettings } from '@/runs/runs';
import type { Step } from '@/steps/steps';
import {
  type ParamSpec,
  type ProblemWithParamSpec,
  type RunStatus,
  type RunTiming,
  type PavingStats,
  type ProverResponse,
  type ProverRequest,
  type ProblemTexts,
  type ProblemValidatedResponse,
  sendProverRequest,
} from './proverMessage';
import { getProverWS } from './proverWS';

export type RunInfo = {
  runId: string;
  /** the run's number, shown as #1, #2, ..., counted from 1 in each page session */
  seq: number;
  /** when the run was started, in milliseconds since the epoch */
  startedAt: number;
  /** a label for the problem; the prover identifies it by its hashes */
  problemName: string;
  problem: Problem;
  /** the problem's parameters and its texts in the problem editor, to restore the run bar and the editor */
  paramSpecs: ParamSpec[];
  texts: EditorTexts;
  paramValues: Record<string, number>;
  settings: RunSettings;
  status: RunStatus;
  /** how long the run has taken so far, or in total once finished; null until the prover reports it */
  timing: RunTiming | null;
  steps: Step[];
  /**
   * How much of the problem's box has been decided.
   * For a run without steps, the prover sends it as the run progresses.
   * For a run with steps, it is computed from the steps when the run finishes;
   * while the run is underway, the steps store computes it.
   */
  stats: PavingStats | null;
  /** evaluation info of progress steps by their problem, only for the steps for which it has been requested */
  evalInfos: Record<ProblemHash, EvalInfo>;
  /** why the solver did not start, when the status is SolverFailed */
  failure: string | null;
};

export const useProverStore = defineStore('prover', () => {
  const exampleProblemsList: Ref<Array<[string, ProblemWithParamSpec]>> = ref([]);
  /** the example problems as the texts of the problem editor, by name */
  const exampleTexts: Ref<Record<string, ProblemTexts>> = ref({});
  const boxes: Ref<Record<BoxHash, Box>> = ref({});
  const exprs: Ref<Record<ExprHash, ExprF<ExprHash>>> = ref({});
  const forms: Ref<Record<FormHash, FormF<ExprHash, FormHash>>> = ref({});
  const runs: Ref<Record<string, RunInfo>> = ref({});
  const currentRunId: Ref<string | null> = ref(null);
  let lastRunSeq = 0;

  /** whether a run has been started and has not ended yet; only one run can be underway at a time */
  const isRunUnderway = computed(() =>
    Object.values(runs.value).some((run) => isUnderway(run.status)),
  );

  const exampleProblems = computed(() => Object.fromEntries(exampleProblemsList.value));

  const exports = {
    exampleProblemsList,
    exampleTexts,
    validateProblem,
    boxes,
    exprs,
    forms,
    runs,
    currentRunId,
    isRunUnderway,
    getBox,
    getExpr,
    getForm,
    resetRunId,
    startRun,
    getRunInfo,
    requestEvalInfo,
    getEvalInfo,
    exampleProblems,
  };

  function getExpr(exprHash: ExprHash): Expr {
    return exprHashToExpr(exprHash, exprs.value);
  }

  function getForm(formHash: FormHash): Form | undefined {
    return formHashToForm(formHash, forms.value, exprs.value);
  }

  function getBox(boxHash: BoxHash): Box {
    const box = boxes.value[boxHash];
    if (!box) {
      console.log(`boxes.value = `, boxes.value);
      console.log(`typeof(boxHash) = `, typeof boxHash);

      throw new Error(`Box with hash ${boxHash} not found`);
    }
    return box;
  }

  function resetRunId() {
    currentRunId.value = null;
  }

  /** start a run and make it the current run, unless a run is underway */
  async function startRun(
    chosenProblem: ChosenProblem,
    paramValues: Record<string, number>,
    settings: RunSettings,
  ) {
    const problem = chosenProblem.problem;
    if (isRunUnderway.value) return;
    const runId = generateRunId();
    // record the run before waiting for the connection, so that no second run can start meanwhile
    runs.value[runId] = reactive({
      runId,
      seq: ++lastRunSeq,
      startedAt: Date.now(),
      problemName: chosenProblem.name,
      problem,
      paramSpecs: chosenProblem.paramSpecs,
      texts: { ...chosenProblem.texts },
      paramValues: { ...paramValues },
      settings: { ...settings },
      status: 'RequestSent',
      timing: null,
      steps: [],
      stats: null,
      evalInfos: {},
      failure: null,
    });
    currentRunId.value = runId;

    const ws = await getProverWS();
    const message: ProverRequest = {
      tag: 'RequestRunSolver',
      contents: {
        runId,
        problem: { scope: problem.scope, constraint: problem.constraint },
        paramValues,
        ...settings,
      },
    };
    sendProverRequest(ws, message);
  }

  // validations that have been sent and not answered yet, by their id
  const pendingValidations = new Map<string, (response: ProblemValidatedResponse) => void>();

  /**
   * Ask the prover to read a problem from the texts of the problem editor.
   * The returned promise resolves with the prover's response, by which time the problem's box and nodes,
   * if it has no errors, are in this store.
   */
  async function validateProblem(
    validationId: string,
    boxText: string,
    formulaText: string,
  ): Promise<ProblemValidatedResponse> {
    const ws = await getProverWS();
    return new Promise((resolve) => {
      pendingValidations.set(validationId, resolve);
      sendProverRequest(ws, {
        tag: 'RequestValidateProblem',
        contents: { validationId, boxText, formulaText },
      });
    });
  }

  function generateRunId(): string {
    // generate a random 12-character alphanumeric string
    return Math.random().toString(36).substring(2, 14);
  }

  function getRunInfo(runId: string): DeepReadonly<RunInfo> | null {
    const runInfo = runs.value[runId];
    if (!runInfo) return null;
    return readonly(runInfo);
  }

  // evaluation info requests that have been sent and not answered yet
  const pendingEvalInfoRequests = new Set<string>();

  /**
   * Ask the prover for the evaluation info of the progress step that solved the given problem,
   * unless it is already available or has already been requested.
   * The info becomes available via getEvalInfo when the prover responds.
   */
  async function requestEvalInfo(runId: string, problem: Problem) {
    const problemHash = problemToProblemHash(problem);
    const requestKey = `${runId}|${problemHash}`;
    if (runs.value[runId]?.evalInfos[problemHash]) return;
    if (pendingEvalInfoRequests.has(requestKey)) return;
    pendingEvalInfoRequests.add(requestKey);

    const ws = await getProverWS();
    const message: ProverRequest = {
      tag: 'RequestGetEvalInfo',
      contents: { runId, problem: { scope: problem.scope, constraint: problem.constraint } },
    };
    sendProverRequest(ws, message);
  }

  /** The evaluation info of the step for the given problem, if it has been received (see requestEvalInfo). */
  function getEvalInfo(runId: string, problem: Problem): EvalInfo | undefined {
    return runs.value[runId]?.evalInfos[problemToProblemHash(problem)];
  }

  //////////////////////////////////////////
  // Updating state based on prover messages
  //////////////////////////////////////////

  async function _watchProverMessages() {
    const ws = await getProverWS();
    ws.addEventListener('message', (ws, event) => {
      // console.log(`ws message event:`, event);

      const message: ProverResponse = JSON.parse(event.data);
      console.log(`ws message:`, message);
      switch (message.tag) {
        case 'ResponseExampleProblems': {
          exampleProblemsList.value = message.contents.problems;
          exampleTexts.value = message.contents.texts ?? {};
          boxes.value = { ...boxes.value, ...message.contents.boxes };
          break;
        }
        case 'ResponseProblemValidated': {
          const response = message.contents;
          if (response.result) {
            boxes.value = { ...boxes.value, ...response.result.boxes };
            exprs.value = { ...exprs.value, ...response.result.exprs };
            forms.value = { ...forms.value, ...response.result.forms };
          }
          const resolve = pendingValidations.get(response.validationId);
          if (resolve) {
            pendingValidations.delete(response.validationId);
            resolve(response);
          }
          break;
        }
        case 'ResponseNewFormulaNodes': {
          exprs.value = { ...exprs.value, ...message.contents.exprs };
          forms.value = { ...forms.value, ...message.contents.forms };
          break;
        }
        case 'ResponseSolverRunStatusUpdate': {
          const { runId, status, timing, newSteps, newBoxes, stats, failure } = message.contents;
          const run = runs.value[runId];
          if (run) {
            run.status = status;
            run.timing = timing;
            run.failure = failure;
            if (stats) {
              run.stats = stats;
            }
            // absorb new steps and boxes
            if (!_.isEmpty(newSteps)) {
              run.steps = [...run.steps, ...newSteps];
            }
            if (!_.isEmpty(newBoxes)) {
              boxes.value = { ...boxes.value, ...newBoxes };
            }
            // keep the stats of a finished run with steps, so that they can be shown without recomputing them
            if (status === 'SolverFinished' && run.settings.sendSteps) {
              const rootScope = rootScopeOfSteps(run.steps);
              if (rootScope) run.stats = pavingStatsFromSteps(getBox(rootScope), run.steps, getBox);
            }
          } else {
            console.warn(`Received run status for unknown runId ${runId}`);
          }
          break;
        }
        case 'ResponseEvalInfo': {
          const { runId, problem, evalInfo } = message.contents;
          const problemHash = problemToProblemHash(problem);
          pendingEvalInfoRequests.delete(`${runId}|${problemHash}`);
          if (!evalInfo) {
            console.warn(
              `Prover has no evaluation info for problem ${problemHash} in run ${runId}`,
            );
          } else if (runs.value[runId]) {
            runs.value[runId].evalInfos[problemHash] = evalInfo;
          }
          break;
        }
        default:
          console.warn('Unrecognised message from prover backend:', message);
      }
    });
  }

  // start watching for messages from the prover backend
  _watchProverMessages();

  /////////////////////////
  // initialise the store
  /////////////////////////

  let listeningToFormulaFragments = false;

  // when exampleProblems is first assigned, request the formula fragments stream
  watch(exampleProblems, async () => {
    // do this only once when exampleProblems is first assigned
    if (_.isEmpty(exampleProblems.value)) return;
    if (listeningToFormulaFragments) return;
    listeningToFormulaFragments = true;

    const ws = await getProverWS();
    const message: ProverRequest = {
      tag: 'RequestKeepGettingFormulaNodes',
      contents: [],
    };
    sendProverRequest(ws, message);
  });

  // request example problems on store initialisation
  requestExampleProblems();

  async function requestExampleProblems() {
    const ws = await getProverWS();
    const message: ProverRequest = {
      tag: 'RequestGetExampleProblems',
      contents: [],
    };
    sendProverRequest(ws, message);
  }

  return exports;
});
