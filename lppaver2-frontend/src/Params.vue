<script lang="ts" setup>
  import { computed, ref, watch, type DeepReadonly } from 'vue';
  import { storeToRefs } from 'pinia';
  import { useStepsStore } from './steps/stepsStore';
  import { useProverStore } from './proverLink/proverStore.ts';
  import type { Arithmetic, ParamSpec } from './proverLink/proverMessage.ts';
  import { useProblemEditorStore } from './problems/problemEditorStore';
  import { getStepColour, getTruthColour } from './styling.ts';

  const stepsStore = useStepsStore();
  const { numberOfSteps, stepsStats } = storeToRefs(stepsStore);
  const proverStore = useProverStore();
  const { currentRunId } = storeToRefs(proverStore);
  const problemEditorStore = useProblemEditorStore();
  // the problem chosen in the problem editor
  const { currentProblem } = storeToRefs(problemEditorStore);

  const currentRunInfo = computed(() => {
    if (!currentRunId.value) return null;
    return proverStore.getRunInfo(currentRunId.value);
  });

  const currentRunStatus = computed(() => currentRunInfo.value?.status ?? null);

  const currentRunTiming = computed(() => currentRunInfo.value?.timing ?? null);

  // Without steps, the prover sends the stats, otherwise they are computed from the steps.
  const currentRunSendsSteps = computed(() => currentRunInfo.value?.sendSteps ?? true);
  const shownStats = computed(() =>
    currentRunSendsSteps.value ? stepsStats.value : (currentRunInfo.value?.stats ?? undefined),
  );

  function formatSeconds(seconds: number): string {
    return `${seconds.toFixed(2)} s`;
  }

  const canStartRun = computed(
    () => currentProblem.value !== null && currentRunStatus.value !== 'SolverRunning',
  );

  type ArithType = 'BallArithmetic' | 'AffineArithmetic';

  const selectedArithType = ref<ArithType>('BallArithmetic');
  const selectedPrecision = ref<number>(100);
  const selectedMaxTerms = ref<number>(10);
  const useLinearPrune = ref<boolean>(true);
  const useSimplexAA = ref<boolean>(false);
  const useSimplexAD = ref<boolean>(false);
  // AA linearisations need affine-arithmetic evaluation
  const canUseSimplexAA = computed(() => selectedArithType.value === 'AffineArithmetic');

  const selectedArithmetic = computed<Arithmetic>(() => {
    return selectedArithType.value === 'BallArithmetic'
      ? { tag: 'BallArithmetic', precision: selectedPrecision.value }
      : {
          tag: 'AffineArithmetic',
          precision: selectedPrecision.value,
          maxTerms: selectedMaxTerms.value,
        };
  });

  const giveUpAccuracy = ref<number>(0.01);
  const numberOfThreads = ref<number>(1);
  // without steps, the solver runs faster and only the status and stats are shown
  const showSteps = ref<boolean>(true);

  type ParamValue = {
    spec: DeepReadonly<ParamSpec>;
    val: number;
  };

  const params = ref<ParamValue[]>([]);

  function run() {
    if (!currentProblem.value) return;

    // transform params array into a record of paramName -> val
    const paramsObj: Record<string, number> = {};
    for (const param of params.value) {
      paramsObj[param.spec.paramName] = param.val;
    }

    stepsStore.resetSteps();

    proverStore.startRun(
      currentProblem.value.name,
      currentProblem.value.problem,
      paramsObj,
      selectedArithmetic.value,
      {
        useLinearPrune: useLinearPrune.value,
        useSimplexAA: useSimplexAA.value && canUseSimplexAA.value,
        useSimplexAD: useSimplexAD.value,
      },
      giveUpAccuracy.value,
      numberOfThreads.value,
      showSteps.value,
    );
  }

  watch(currentProblem, (newProblem) => {
    if (newProblem) {
      proverStore.resetRunId();
      stepsStore.previewProblem(newProblem.problem);
      params.value = newProblem.paramSpecs.map((spec) => ({
        spec,
        val: spec.defaultValue,
      }));
    }
  });
</script>

<template>
  <div class="d-flex align-items-baseline gap-2">
    <!-- the current problem, chosen in the problem editor -->
    <div class="mb-2 d-flex align-items-baseline gap-2">
      <span class="fw-semibold text-nowrap">{{ currentProblem?.name ?? 'No problem' }}</span>
      <button
        type="button"
        class="btn btn-outline-secondary btn-sm text-nowrap"
        @click="problemEditorStore.open()"
      >
        <i class="bi bi-pencil-square me-1"></i>Problem…
      </button>
    </div>
    <!-- parameter inputs -->
    <div v-if="params.length > 0">
      <div
        v-for="param in params"
        :key="param.spec.paramName"
        class="d-flex align-items-baseline gap-2"
      >
        <label :for="param.spec.paramName" class="form-label">{{ param.spec.paramName }}</label>
        <input
          type="number"
          class="form-control"
          style="width: 7em"
          :id="param.spec.paramName"
          v-model.number="param.val"
          :min="param.spec.minValue"
          :max="param.spec.maxValue"
          :step="undefined"
        />
      </div>
    </div>
    <div class="flex-grow-1">&nbsp;</div>
    <!-- Choice of arithmetic -->
    <select class="form-select w-auto" v-model="selectedArithType">
      <option value="BallArithmetic">MP Interval Arithmetic</option>
      <option value="AffineArithmetic">MP Affine Arithmetic</option>
    </select>
    <div class="form-check">
      <input
        class="form-check-input"
        type="checkbox"
        id="useLinearPrune"
        v-model="useLinearPrune"
      />
      <label class="form-check-label" for="useLinearPrune">Linear pruning</label>
    </div>
    <div class="form-check">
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
    <div class="form-check">
      <input class="form-check-input" type="checkbox" id="useSimplexAD" v-model="useSimplexAD" />
      <label class="form-check-label" for="useSimplexAD">Simplex (AD)</label>
    </div>
    <!-- Input max size of box before giving up -->
    <label for="giveUpAccuracy" class="form-label">Max box size: </label>
    <input
      type="number"
      class="form-control w-auto"
      id="giveUpAccuracy"
      v-model.number="giveUpAccuracy"
      step="0.01"
    />
    <!-- Input number of solver threads -->
    <label for="numberOfThreads" class="form-label">Threads: </label>
    <input
      type="number"
      class="form-control w-auto"
      id="numberOfThreads"
      v-model.number="numberOfThreads"
      min="1"
      max="64"
      step="1"
    />
    <div class="form-check">
      <input class="form-check-input" type="checkbox" id="showSteps" v-model="showSteps" />
      <label
        class="form-check-label"
        for="showSteps"
        title="Without steps, the solver runs faster and only the run status and percentages are shown"
        >Show steps</label
      >
    </div>
    <!-- run button -->
    <button :disabled="!canStartRun" class="btn btn-primary" @click="run">Run</button>
  </div>
  <div class="d-flex align-items-baseline">
    <div class="mx-2">
      <span v-if="currentRunStatus === 'RequestSent'">Run in progress...</span>
      <span v-else-if="currentRunStatus === 'SolverRunning'">Run in progress...</span>
      <span v-else-if="currentRunStatus === 'SolverFinished'">Run finished</span>
      <span v-else-if="currentRunStatus === 'SolverFailed'" class="text-danger"
        >Run failed: {{ currentRunInfo?.failure }}</span
      >
      <span
        v-if="currentRunTiming && currentRunStatus !== 'SolverFailed'"
        class="ms-2"
        title="Wall clock time and CPU time of the prover process summed over all its threads"
      >
        {{ currentRunStatus === 'SolverFinished' ? 'in' : 'after' }}
        {{ formatSeconds(currentRunTiming.wallSeconds) }} (CPU
        {{ formatSeconds(currentRunTiming.cpuSeconds) }})
      </span>
    </div>
    <div v-if="shownStats" class="d-flex align-items-baseline gap-2">
      <span v-if="currentRunSendsSteps" class="p-1">{{ numberOfSteps }} step(s)</span>
      <span class="p-1" :style="{ backgroundColor: getTruthColour('CertainTrue') }"
        >Inner: {{ shownStats.percentInner.toFixed(2) }}%
      </span>
      <span class="p-1" :style="{ backgroundColor: getTruthColour('CertainFalse') }"
        >Outer: {{ shownStats.percentOuter.toFixed(2) }}%
      </span>
      <span class="p-1" :style="{ backgroundColor: getTruthColour('TrueOrFalse') }"
        >GivenUp: {{ shownStats.percentGivenUp.toFixed(2) }}%
      </span>
      <span class="p-1" :style="{ backgroundColor: getStepColour(null) }"
        >Todo: {{ shownStats.percentTodo.toFixed(2) }}%
      </span>
    </div>
  </div>
</template>
