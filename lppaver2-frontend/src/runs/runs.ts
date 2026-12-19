import _ from 'lodash';
import { getBoxVolume, type Box, type BoxHash } from '@/boxes/boxes';
import { sameProblem, type Problem } from '@/problems/problems';
import type { Arithmetic, PavingStats, RunStatus } from '@/proverLink/proverMessage';
import { getStepProblem, type Step } from '@/steps/steps';

/** the solver settings a run was started with, as sent in its RunSolverRequest */
export type RunSettings = {
  arithmetic: Arithmetic;
  useLinearPrune: boolean;
  useSimplexAA: boolean;
  useSimplexAD: boolean;
  giveUpAccuracy: number;
  numberOfThreads: number;
  /** whether the prover sends the steps of the run */
  sendSteps: boolean;
};

/** what a run is started with: the run bar's problem, parameter values and settings */
export type RunSetup = {
  problemName: string;
  problem: Problem;
  paramValues: Readonly<Record<string, number>>;
  settings: RunSettings;
};

/** whether two runs are, or would be, started with the same problem, parameter values and settings */
export function sameSetup(s1: RunSetup, s2: RunSetup): boolean {
  return (
    s1.problemName === s2.problemName
    && sameProblem(s1.problem, s2.problem)
    && _.isEqual(s1.paramValues, s2.paramValues)
    && _.isEqual(s1.settings, s2.settings)
  );
}

/** whether a run with this status has been started and has not ended yet */
export function isUnderway(status: RunStatus): boolean {
  return status === 'RequestSent' || status === 'SolverRunning';
}

/** whether any of the runs has been started and has not ended yet */
export function anyUnderway(runs: Iterable<{ status: RunStatus }>): boolean {
  for (const run of runs) {
    if (isUnderway(run.status)) return true;
  }
  return false;
}

/** the runs ordered from the newest to the oldest, by their sequence number */
export function newestFirst<R extends { seq: number }>(runs: Iterable<R>): R[] {
  return [...runs].sort((r1, r2) => r2.seq - r1.seq);
}

/** a short summary of a run's settings, eg "AA p100 t10 · linear, simplex AD · max box 0.01 · 4 threads" */
export function settingsSummary(settings: RunSettings): string {
  const arith = settings.arithmetic;
  const arithText =
    arith.tag === 'BallArithmetic'
      ? `IA p${arith.precision}`
      : `AA p${arith.precision} t${arith.maxTerms}`;
  const pruning = [
    settings.useLinearPrune ? 'linear' : null,
    settings.useSimplexAA ? 'simplex AA' : null,
    settings.useSimplexAD ? 'simplex AD' : null,
  ].filter((p) => p !== null);
  const pruningText = pruning.length > 0 ? pruning.join(', ') : 'no pruning';
  const threads = settings.numberOfThreads;
  const threadsText = `${threads} thread${threads === 1 ? '' : 's'}`;
  return [arithText, pruningText, `max box ${settings.giveUpAccuracy}`, threadsText].join(' · ');
}

/** the parameter values of a run, eg "eps = 0.1, k = 2", or "" if it has none */
export function paramValuesSummary(paramValues: Readonly<Record<string, number>>): string {
  return Object.entries(paramValues)
    .map(([name, value]) => `${name} = ${value}`)
    .join(', ');
}

export function formatSeconds(seconds: number): string {
  return `${seconds.toFixed(2)} s`;
}

/** the steps that are shown in the step tree, ie all except the InitStep and the DoneStep */
export function shownSteps<S extends Step>(steps: readonly S[]): S[] {
  return steps.filter((step) => step.tag !== 'InitStep' && step.tag !== 'DoneStep');
}

/** the scope of the problem of a run's first step that has one, ie the run's problem box with its parameter values */
export function rootScopeOfSteps(steps: readonly Step[]): BoxHash | null {
  for (const step of steps) {
    const problem = getStepProblem(step);
    if (problem) return problem.scope;
  }
  return null;
}

/**
 * The percentages of the volume of the root box that the given steps have decided,
 * counted the same way as the prover counts them for runs without steps.
 */
export function pavingStatsFromSteps(
  rootBox: Box,
  steps: readonly Step[],
  getBox: (boxHash: BoxHash) => Box,
): PavingStats {
  const totalVolume = getBoxVolume(rootBox);

  let volumeInner = 0;
  let volumeOuter = 0;
  let volumeGivenUp = 0;
  for (const step of steps) {
    if (step.tag === 'ProgressStep') {
      for (const boxH of step.progressPaving.inner.boxes) volumeInner += getBoxVolume(getBox(boxH));
      for (const boxH of step.progressPaving.outer.boxes) volumeOuter += getBoxVolume(getBox(boxH));
    } else if (step.tag === 'GiveUpOnProblemStep') {
      volumeGivenUp += getBoxVolume(getBox(step.problem.scope));
    }
  }
  const volumeTodo = totalVolume - (volumeInner + volumeOuter + volumeGivenUp);

  // as the prover does, avoid NaN for a box without volume
  const percent = (volume: number) => (totalVolume > 0 ? (100 * volume) / totalVolume : 0);
  return {
    percentInner: percent(volumeInner),
    percentOuter: percent(volumeOuter),
    percentGivenUp: percent(volumeGivenUp),
    percentTodo: percent(volumeTodo),
  };
}
