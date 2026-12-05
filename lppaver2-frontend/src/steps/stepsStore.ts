import { defineStore, storeToRefs } from 'pinia';
import { computed, ref, watch, type Ref } from 'vue';
import type { EvalInfo, ExprValue } from '@/formulas/evalInfo';
import { problemToProblemHash, type Problem, type ProblemHash } from '@/problems/problems';
import { type ExprHash } from '../formulas/exprs';
import { type FormOrExprHash } from '../formulas/forms';
import { getStepProblem, type Step } from './steps';
import type { PavingStats } from '@/proverLink/proverMessage';
import { useProverStore, type RunInfo } from '@/proverLink/proverStore';
import { pavingStatsFromSteps, shownSteps } from '@/runs/runs';

export const useStepsStore = defineStore('steps', () => {
  const proverStore = useProverStore();
  const { runs, currentRunId } = storeToRefs(proverStore);

  const steps: Ref<Step[]> = ref([]);
  const numberOfSteps = ref(0); // keep steps separately to make it easier to define reactive dependencies
  const _problem2step: Ref<Record<ProblemHash, Step>> = ref({});
  const rootProblem: Ref<Problem | null> = ref(null);
  const focusedProblem: Ref<Problem | null> = ref(null);
  const focusedProblemSubFormExpr: Ref<FormOrExprHash | null> = ref(null); // set in App.vue when user clicks on a sub-form or sub-expr
  const zoomedProblem: Ref<Problem | null> = ref(null);

  // The evaluation info of the focused step.
  // It is undefined until the prover sends it in response to the request made when the step gets focused.
  const focusedEvalInfo = computed<EvalInfo | undefined>(() =>
    focusedProblem.value ? evalInfoFromProblem(focusedProblem.value) : undefined,
  );

  const focusedExprValues = computed<Record<ExprHash, ExprValue> | undefined>(
    () => focusedEvalInfo.value?.exprValues,
  );

  const stepsStats = computed<PavingStats | undefined>(() => {
    if (!rootProblem.value) return undefined;
    const rootBox = proverStore.getBox(rootProblem.value.scope);
    return pavingStatsFromSteps(rootBox, steps.value, proverStore.getBox);
  });

  const exports = {
    steps,
    numberOfSteps,
    _problem2step,
    rootProblem,
    focusedProblem,
    focusedProblemSubFormExpr,
    zoomedProblem,
    previewProblem,
    showRun,
    setInitProblem,
    resetSteps,
    resetView,
    stepFromProblem,
    evalInfoFromProblem,
    focusedExprValues,
    stepsStats,
  };

  async function resetSteps() {
    steps.value = [];
    numberOfSteps.value = 0;
    _problem2step.value = {};
    setInitProblem(null);
  }

  async function setInitProblem(initProblem: Problem | null) {
    rootProblem.value = initProblem;
    zoomedProblem.value = initProblem;
    focusedProblem.value = initProblem;
    focusedProblemSubFormExpr.value = null;
  }

  async function previewProblem(problem: Problem) {
    resetSteps();
    setInitProblem(problem);
  }

  /**
   * Make the given run the current run and show it: its steps, or, for a run without steps
   * or one that failed to start, its problem.
   * Refuses, returning false, while a run is underway, so that the view stays on the running run.
   */
  function showRun(runId: string): boolean {
    const run = runs.value[runId];
    if (!run || proverStore.isRunUnderway) return false;
    if (runId === currentRunId.value) return true;
    resetView(run);
    currentRunId.value = runId;
    return true;
  }

  /**
   * Clear the view for the given run, before it becomes the current run.
   * The steps of a run with steps are then shown as they come; the root problem is set from the first of them,
   * whose box includes the parameter values. A run without steps, or one that failed to start, shows its problem.
   */
  function resetView(run: Pick<RunInfo, 'problem' | 'settings' | 'status'>) {
    if (run.settings.sendSteps && run.status !== 'SolverFailed') {
      resetSteps();
    } else {
      previewProblem(run.problem);
    }
  }

  function stepFromProblem(p: Problem): Step | null {
    const problemHash = problemToProblemHash(p);
    const step = _problem2step.value[problemHash];
    if (!step) {
      return null;
    }
    return step;
  }

  /** The evaluation info of the step for the given problem, available only once the step has been focused. */
  function evalInfoFromProblem(p: Problem): EvalInfo | undefined {
    if (!currentRunId.value) return undefined;
    return proverStore.getEvalInfo(currentRunId.value, p);
  }

  // request the evaluation info of a step from the prover when the step gets focused
  const focusedStep = computed(() =>
    focusedProblem.value ? stepFromProblem(focusedProblem.value) : null,
  );
  watch(focusedStep, (step) => {
    if (step?.tag !== 'ProgressStep' || !currentRunId.value) return;
    proverStore.requestEvalInfo(currentRunId.value, step.problem);
  });
  // track the steps of the current run
  const currentRunSteps = computed(() => {
    const steps = runs.value[currentRunId.value ?? '']?.steps;
    if (!steps || steps.length == 0) return undefined;
    return steps;
  });

  watch(currentRunSteps, () => {
    if (!currentRunSteps.value) return;
    const stepsExceptInitDone = shownSteps(currentRunSteps.value);
    steps.value = stepsExceptInitDone;
    numberOfSteps.value = stepsExceptInitDone.length;
    _problem2step.value = {};
    // build the problem2step mapping for all steps except InitStep
    for (const step of stepsExceptInitDone) {
      const problem = getStepProblem(step);
      if (problem) {
        const problemHash = problemToProblemHash(problem);
        _problem2step.value[problemHash] = step;
      }
    }
    // if not set, set the root problem to the problem of the first step (if it exists)
    if (rootProblem.value === null && stepsExceptInitDone.length > 0) {
      const firstStepProblem = getStepProblem(stepsExceptInitDone[0]!);
      if (firstStepProblem) {
        setInitProblem(firstStepProblem);
      }
    }
  });

  return exports;
});
