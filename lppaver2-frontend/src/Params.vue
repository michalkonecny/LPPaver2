<script lang="ts" setup>
  import { computed } from 'vue';
  import { storeToRefs } from 'pinia';
  import { useStepsStore } from './steps/stepsStore';
  import { useProverStore } from './proverLink/proverStore.ts';
  import { useProblemEditorStore } from './problems/problemEditorStore';
  import { useRunBarStore } from './runs/runBarStore';
  import { useRunListStore } from './runs/runListStore';
  import { formatSeconds } from './runs/runs';
  import { getStepColour, getTruthColour } from './styling.ts';

  const stepsStore = useStepsStore();
  const { numberOfSteps, stepsStats } = storeToRefs(stepsStore);
  const proverStore = useProverStore();
  const { currentRunId, isRunUnderway, runs } = storeToRefs(proverStore);
  const runListStore = useRunListStore();
  const numberOfRuns = computed(() => Object.keys(runs.value).length);
  const problemEditorStore = useProblemEditorStore();
  // the problem chosen in the problem editor
  const { currentProblem } = storeToRefs(problemEditorStore);
  // the parameter values and solver settings of the next run
  const runBarStore = useRunBarStore();
  const {
    arithType: selectedArithType,
    useLinearPrune,
    useSimplexAA,
    useSimplexAD,
    canUseSimplexAA,
    giveUpAccuracy,
    numberOfThreads,
    showSteps,
    params,
  } = storeToRefs(runBarStore);

  const currentRunInfo = computed(() => {
    if (!currentRunId.value) return null;
    return proverStore.getRunInfo(currentRunId.value);
  });

  const currentRunStatus = computed(() => currentRunInfo.value?.status ?? null);

  const currentRunTiming = computed(() => currentRunInfo.value?.timing ?? null);

  // Without steps, the prover sends the stats, otherwise they are computed from the steps.
  const currentRunSendsSteps = computed(() => currentRunInfo.value?.settings.sendSteps ?? true);
  const shownStats = computed(() =>
    currentRunSendsSteps.value ? stepsStats.value : (currentRunInfo.value?.stats ?? undefined),
  );

  /** the status of a run that has not failed, as one text with its timing so far,
   *  eg "Run finished in 0.02 s (CPU 0.02 s)" */
  const runProgressText = computed(() => {
    const status = currentRunStatus.value;
    if (!status || status === 'SolverFailed') return null;
    const finished = status === 'SolverFinished';
    const text = finished ? 'Run finished' : 'Run in progress...';
    const timing = currentRunTiming.value;
    if (!timing) return text;
    const wall = formatSeconds(timing.wallSeconds);
    const cpu = formatSeconds(timing.cpuSeconds);
    return `${text} ${finished ? 'in' : 'after'} ${wall} (CPU ${cpu})`;
  });

  // only one run can be underway at a time
  const canStartRun = computed(() => currentProblem.value !== null && !isRunUnderway.value);

  function run() {
    if (!currentProblem.value) return;
    const settings = runBarStore.settings;
    stepsStore.resetView({
      problem: currentProblem.value.problem,
      settings,
      status: 'RequestSent',
    });
    proverStore.startRun(currentProblem.value, runBarStore.paramValues, settings);
  }
</script>

<template>
  <!-- the controls: the problem, then the solver settings and running, each wrapping as a whole
       when the window is narrow; small text to match the small controls -->
  <div class="d-flex flex-wrap align-items-center column-gap-4 row-gap-1 small">
    <!-- the current problem, chosen in the problem editor, and its parameters -->
    <div class="d-flex flex-wrap align-items-center column-gap-3 row-gap-1">
      <div class="d-flex align-items-center gap-2">
        <span class="fw-semibold text-nowrap">{{ currentProblem?.name ?? 'No problem' }}</span>
        <button
          type="button"
          class="btn btn-outline-secondary btn-sm text-nowrap"
          @click="problemEditorStore.open()"
        >
          <i class="bi bi-pencil-square me-1"></i>Problem…
        </button>
      </div>
      <div
        v-for="param in params"
        :key="param.spec.paramName"
        class="d-flex align-items-center gap-1"
      >
        <label :for="param.spec.paramName" class="text-nowrap">{{ param.spec.paramName }}</label>
        <input
          type="number"
          class="form-control form-control-sm"
          style="width: 5em"
          :id="param.spec.paramName"
          v-model.number="param.val"
          :min="param.spec.minValue"
          :max="param.spec.maxValue"
          :step="undefined"
        />
      </div>
    </div>
    <!-- solver settings and running; growing to fill the row keeps Run at the right -->
    <div class="d-flex flex-wrap align-items-center column-gap-4 row-gap-1 flex-grow-1">
      <div class="d-flex flex-wrap align-items-center column-gap-3 row-gap-1">
        <select
          class="form-select form-select-sm w-auto"
          v-model="selectedArithType"
          aria-label="Arithmetic"
        >
          <option value="BallArithmetic">MP Interval Arithmetic</option>
          <option value="AffineArithmetic">MP Affine Arithmetic</option>
        </select>
        <div class="form-check mb-0 text-nowrap">
          <input
            class="form-check-input"
            type="checkbox"
            id="useLinearPrune"
            v-model="useLinearPrune"
          />
          <label class="form-check-label" for="useLinearPrune">Linear pruning</label>
        </div>
        <div class="form-check mb-0 text-nowrap">
          <input
            class="form-check-input"
            type="checkbox"
            id="useSimplexAA"
            v-model="useSimplexAA"
            :disabled="!canUseSimplexAA"
          />
          <label class="form-check-label" for="useSimplexAA" title="Requires affine arithmetic"
            >Simplex (AA)</label
          >
        </div>
        <div class="form-check mb-0 text-nowrap">
          <input
            class="form-check-input"
            type="checkbox"
            id="useSimplexAD"
            v-model="useSimplexAD"
          />
          <label class="form-check-label" for="useSimplexAD">Simplex (AD)</label>
        </div>
        <!-- the max size of a box before giving up on it -->
        <div class="d-flex align-items-center gap-1">
          <label for="giveUpAccuracy" class="text-nowrap">Max box size</label>
          <input
            type="number"
            class="form-control form-control-sm"
            style="width: 5em"
            id="giveUpAccuracy"
            v-model.number="giveUpAccuracy"
            step="0.01"
          />
        </div>
        <!-- the number of solver threads -->
        <div class="d-flex align-items-center gap-1">
          <label for="numberOfThreads" class="text-nowrap">Threads</label>
          <input
            type="number"
            class="form-control form-control-sm"
            style="width: 4em"
            id="numberOfThreads"
            v-model.number="numberOfThreads"
            min="1"
            max="64"
            step="1"
          />
        </div>
      </div>
      <div class="d-flex align-items-center gap-3 ms-auto">
        <div class="form-check mb-0 text-nowrap">
          <input class="form-check-input" type="checkbox" id="showSteps" v-model="showSteps" />
          <label
            class="form-check-label"
            for="showSteps"
            title="Without steps, the solver runs faster and only the run status and percentages are shown"
            >Show steps</label
          >
        </div>
        <button :disabled="!canStartRun" class="btn btn-primary btn-sm px-4" @click="run">
          Run
        </button>
      </div>
    </div>
  </div>
  <!-- the run status, on a line of its own that keeps its height when there is no run -->
  <div
    class="d-flex align-items-center column-gap-2 border-top mt-1 pt-1 small"
    style="min-height: 1.7rem; min-width: 0"
  >
    <span v-if="currentRunInfo" class="fw-semibold text-nowrap">#{{ currentRunInfo.seq }}</span>
    <span v-if="!currentRunStatus" class="text-body-secondary">{{
      currentProblem ? 'Not run yet' : 'Choose a problem with the Problem… button'
    }}</span>
    <span
      v-else-if="currentRunStatus === 'SolverFailed'"
      class="text-danger text-truncate"
      :title="currentRunInfo?.failure ?? undefined"
      >Run failed: {{ currentRunInfo?.failure }}</span
    >
    <span
      v-else
      class="text-nowrap"
      :title="
        currentRunTiming
          ? 'Wall clock time and CPU time of the prover process summed over all its threads'
          : undefined
      "
      >{{ runProgressText }}</span
    >
    <!-- only for a run: the preview of a problem has no steps and nothing decided -->
    <template v-if="currentRunInfo && shownStats && currentRunStatus !== 'SolverFailed'">
      <span v-if="currentRunSendsSteps" class="text-nowrap ms-2">{{ numberOfSteps }} step(s)</span>
      <span
        class="px-2 rounded text-nowrap"
        :style="{ backgroundColor: getTruthColour('CertainTrue') }"
        >Inner: {{ shownStats.percentInner.toFixed(2) }}%</span
      >
      <span
        class="px-2 rounded text-nowrap"
        :style="{ backgroundColor: getTruthColour('CertainFalse') }"
        >Outer: {{ shownStats.percentOuter.toFixed(2) }}%</span
      >
      <span
        class="px-2 rounded text-nowrap"
        :style="{ backgroundColor: getTruthColour('TrueOrFalse') }"
        >GivenUp: {{ shownStats.percentGivenUp.toFixed(2) }}%</span
      >
      <span class="px-2 rounded text-nowrap" :style="{ backgroundColor: getStepColour(null) }"
        >Todo: {{ shownStats.percentTodo.toFixed(2) }}%</span
      >
    </template>
    <!-- the list of the runs of this page session, for showing an earlier run -->
    <button
      type="button"
      class="btn btn-outline-secondary btn-sm py-0 text-nowrap ms-auto"
      :disabled="numberOfRuns === 0"
      @click="runListStore.open()"
    >
      <i class="bi bi-list-ul me-1"></i>Runs ({{ numberOfRuns }})
    </button>
  </div>
</template>
