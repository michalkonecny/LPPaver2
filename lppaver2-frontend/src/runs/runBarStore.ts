import { defineStore } from 'pinia';
import { computed, ref, type DeepReadonly } from 'vue';
import type { Arithmetic, ParamSpec } from '@/proverLink/proverMessage';
import type { RunSettings } from './runs';

export type ArithType = Arithmetic['tag'];

export type ParamValue = {
  spec: DeepReadonly<ParamSpec>;
  val: number;
};

/** the values of the parameters, by their name */
export function paramValuesRecord(params: readonly ParamValue[]): Record<string, number> {
  return Object.fromEntries(params.map((param) => [param.spec.paramName, param.val]));
}

/** the parameters with the given values, or with their defaults where a value is missing */
export function paramsWithValues(
  paramSpecs: readonly DeepReadonly<ParamSpec>[],
  values: Readonly<Record<string, number>> = {},
): ParamValue[] {
  return paramSpecs.map((spec) => ({ spec, val: values[spec.paramName] ?? spec.defaultValue }));
}

/** the run bar's parameter values and solver settings, with which the next run is started */
export const useRunBarStore = defineStore('runBar', () => {
  const arithType = ref<ArithType>('BallArithmetic');
  const precision = ref(100);
  const maxTerms = ref(10);
  const useLinearPrune = ref(true);
  const useSimplexAA = ref(false);
  const useSimplexAD = ref(false);
  const giveUpAccuracy = ref(0.01);
  const numberOfThreads = ref(1);
  // without steps, the solver runs faster and only the status and stats are shown
  const showSteps = ref(true);
  const params = ref<ParamValue[]>([]);

  // AA linearisations need affine-arithmetic evaluation
  const canUseSimplexAA = computed(() => arithType.value === 'AffineArithmetic');

  const arithmetic = computed<Arithmetic>(() =>
    arithType.value === 'BallArithmetic'
      ? { tag: 'BallArithmetic', precision: precision.value }
      : { tag: 'AffineArithmetic', precision: precision.value, maxTerms: maxTerms.value },
  );

  /** the settings of the next run, as they are sent to the prover */
  const settings = computed<RunSettings>(() => ({
    arithmetic: arithmetic.value,
    useLinearPrune: useLinearPrune.value,
    useSimplexAA: useSimplexAA.value && canUseSimplexAA.value,
    useSimplexAD: useSimplexAD.value,
    giveUpAccuracy: giveUpAccuracy.value,
    numberOfThreads: numberOfThreads.value,
    sendSteps: showSteps.value,
  }));

  const paramValues = computed(() => paramValuesRecord(params.value));

  /** set the parameters of a newly chosen problem, with their default values */
  function resetParams(paramSpecs: readonly DeepReadonly<ParamSpec>[]) {
    params.value = paramsWithValues(paramSpecs);
  }

  /** set the parameters and the settings to those a run was started with */
  function restore(
    paramSpecs: readonly DeepReadonly<ParamSpec>[],
    values: Readonly<Record<string, number>>,
    runSettings: DeepReadonly<RunSettings>,
  ) {
    params.value = paramsWithValues(paramSpecs, values);
    const arith = runSettings.arithmetic;
    arithType.value = arith.tag;
    precision.value = arith.precision;
    // interval arithmetic has no terms; keep the last number of terms for switching to affine arithmetic
    if (arith.tag === 'AffineArithmetic') maxTerms.value = arith.maxTerms;
    useLinearPrune.value = runSettings.useLinearPrune;
    useSimplexAA.value = runSettings.useSimplexAA;
    useSimplexAD.value = runSettings.useSimplexAD;
    giveUpAccuracy.value = runSettings.giveUpAccuracy;
    numberOfThreads.value = runSettings.numberOfThreads;
    showSteps.value = runSettings.sendSteps;
  }

  return {
    arithType,
    precision,
    maxTerms,
    useLinearPrune,
    useSimplexAA,
    useSimplexAD,
    giveUpAccuracy,
    numberOfThreads,
    showSteps,
    params,
    canUseSimplexAA,
    settings,
    paramValues,
    resetParams,
    restore,
  };
});
