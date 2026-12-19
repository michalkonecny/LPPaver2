import { defineStore } from 'pinia';
import { computed, ref } from 'vue';
import { useProblemEditorStore } from '@/problems/problemEditorStore';
import { useProverStore } from '@/proverLink/proverStore';
import { useStepsStore } from '@/steps/stepsStore';
import { useRunBarStore } from './runBarStore';
import { sameSetup } from './runs';

/** whether the run list is open, and showing a run from it */
export const useRunListStore = defineStore('runList', () => {
  const proverStore = useProverStore();
  const stepsStore = useStepsStore();
  const runBarStore = useRunBarStore();
  const problemEditorStore = useProblemEditorStore();

  const isOpen = ref(false);

  /** whether the run bar is as the shown run was started, so that showing it again would change nothing */
  const runBarMatchesShownRun = computed(() => {
    const runId = proverStore.currentRunId;
    const run = runId ? proverStore.runs[runId] : undefined;
    const chosen = problemEditorStore.currentProblem;
    if (!run || !chosen) return false;
    return sameSetup(run, {
      problemName: chosen.name,
      problem: chosen.problem,
      paramValues: runBarStore.paramValues,
      settings: runBarStore.settings,
    });
  });

  function open() {
    isOpen.value = true;
  }

  function close() {
    isOpen.value = false;
  }

  /**
   * Show a run, and set the run bar to the problem, parameter values and settings it was started with
   * (decision D6 in docs/decisions.md). The problem editor's texts change too, unless they hold unused edits.
   * Refuses, returning false, while a run is underway.
   */
  function show(runId: string): boolean {
    const run = proverStore.runs[runId];
    if (!run || !stepsStore.showRun(runId)) return false;
    runBarStore.restore(run.paramSpecs, run.paramValues, run.settings);
    problemEditorStore.restoreProblem({
      name: run.problemName,
      problem: run.problem,
      paramSpecs: run.paramSpecs,
      texts: { ...run.texts },
    });
    return true;
  }

  return { isOpen, runBarMatchesShownRun, open, close, show };
});
