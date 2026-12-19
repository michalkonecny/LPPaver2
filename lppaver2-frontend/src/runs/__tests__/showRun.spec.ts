import { beforeEach, describe, expect, it, vi } from 'vitest';
import { createPinia, setActivePinia } from 'pinia';
import type { ChosenProblem } from '@/problems/problems';
import { useProblemEditorStore } from '@/problems/problemEditorStore';
import type { ParamSpec, RunStatus } from '@/proverLink/proverMessage';
import { useProverStore, type RunInfo } from '@/proverLink/proverStore';
import { useStepsStore } from '@/steps/stepsStore';
import { paramsWithValues, useRunBarStore } from '../runBarStore';
import { useRunListStore } from '../runListStore';
import type { RunSettings } from '../runs';

// the stores connect to the prover only through getProverWS; never connect in these tests
vi.mock('@/proverLink/proverWS', () => ({ getProverWS: () => new Promise(() => {}) }));

const eps: ParamSpec = { paramName: 'eps', defaultValue: 0.1, minValue: 0, maxValue: 1 };

const circle: ChosenProblem = {
  name: 'circleEps',
  problem: { scope: 'circleBox', constraint: 'circleForm' },
  paramSpecs: [eps],
  texts: { boxText: 'x in [-1, 1]', formulaText: 'x^2 <= eps' },
};

const ellipse: ChosenProblem = {
  name: 'ellipse',
  problem: { scope: 'ellipseBox', constraint: 'ellipseForm' },
  paramSpecs: [],
  texts: { boxText: 'y in [0, 2]', formulaText: 'y <= 1' },
};

const iaSettings: RunSettings = {
  arithmetic: { tag: 'BallArithmetic', precision: 100 },
  useLinearPrune: true,
  useSimplexAA: false,
  useSimplexAD: false,
  giveUpAccuracy: 0.01,
  numberOfThreads: 1,
  sendSteps: true,
};

const aaSettings: RunSettings = {
  arithmetic: { tag: 'AffineArithmetic', precision: 200, maxTerms: 20 },
  useLinearPrune: false,
  useSimplexAA: true,
  useSimplexAD: true,
  giveUpAccuracy: 0.001,
  numberOfThreads: 4,
  sendSteps: false,
};

function mkRun(
  runId: string,
  seq: number,
  chosen: ChosenProblem,
  paramValues: Record<string, number>,
  settings: RunSettings,
  status: RunStatus = 'SolverFinished',
): RunInfo {
  return {
    runId,
    seq,
    startedAt: 0,
    problemName: chosen.name,
    problem: chosen.problem,
    paramSpecs: chosen.paramSpecs,
    texts: chosen.texts,
    paramValues,
    settings,
    status,
    timing: null,
    steps: [],
    stats: null,
    evalInfos: {},
    failure: null,
  };
}

/** make the editor's texts valid, as a validation by the prover would */
function validate(chosen: ChosenProblem) {
  const editor = useProblemEditorStore();
  editor.validation = {
    texts: { boxText: editor.boxText, formulaText: editor.formulaText },
    response: {
      validationId: 'v',
      boxDiagnostics: [],
      formulaDiagnostics: [],
      result: {
        problem: chosen.problem,
        paramSpecs: chosen.paramSpecs,
        boxes: {},
        exprs: {},
        forms: {},
      },
    },
  };
}

/** use a problem in the editor, as a user would after loading and validating it */
function useInEditor(chosen: ChosenProblem) {
  const editor = useProblemEditorStore();
  editor.name = chosen.name;
  editor.boxText = chosen.texts.boxText;
  editor.formulaText = chosen.texts.formulaText;
  validate(chosen);
  editor.useProblem();
}

beforeEach(() => {
  setActivePinia(createPinia());
});

describe('the run bar store', () => {
  it('restores the settings a run was started with', () => {
    const runBar = useRunBarStore();
    runBar.restore([eps], { eps: 0.3 }, aaSettings);
    expect(runBar.settings).toEqual(aaSettings);
    expect(runBar.paramValues).toEqual({ eps: 0.3 });
    runBar.restore([], {}, iaSettings);
    expect(runBar.settings).toEqual(iaSettings);
  });

  it('keeps the number of terms when restoring interval arithmetic', () => {
    const runBar = useRunBarStore();
    runBar.restore([], {}, aaSettings);
    runBar.restore([], {}, iaSettings);
    runBar.arithType = 'AffineArithmetic';
    expect(runBar.settings.arithmetic).toEqual({
      tag: 'AffineArithmetic',
      precision: 100,
      maxTerms: 20,
    });
  });

  it('gives a parameter without a value its default', () => {
    expect(paramsWithValues([eps], {}).map((p) => p.val)).toEqual([0.1]);
  });
});

describe('using a problem in the editor', () => {
  it('sets the default parameter values and shows the problem instead of a run', () => {
    const prover = useProverStore();
    const runBar = useRunBarStore();
    prover.runs = { r1: mkRun('r1', 1, ellipse, {}, iaSettings) };
    prover.currentRunId = 'r1';
    runBar.restore([eps], { eps: 0.5 }, iaSettings);

    useInEditor(circle);

    expect(useProblemEditorStore().currentProblem).toEqual(circle);
    expect(runBar.paramValues).toEqual({ eps: 0.1 });
    expect(prover.currentRunId).toBeNull();
    expect(useStepsStore().rootProblem).toEqual(circle.problem);
  });
});

describe('showing a run from the run list', () => {
  function setUp() {
    const prover = useProverStore();
    useInEditor(ellipse);
    prover.runs = {
      r1: mkRun('r1', 1, circle, { eps: 0.3 }, aaSettings),
      r2: mkRun('r2', 2, ellipse, {}, iaSettings),
    };
    prover.currentRunId = 'r2';
    return { prover, editor: useProblemEditorStore(), runBar: useRunBarStore() };
  }

  it('sets the run bar and the editor to the run', () => {
    const { prover, editor, runBar } = setUp();

    expect(useRunListStore().show('r1')).toBe(true);

    expect(prover.currentRunId).toBe('r1');
    expect(editor.currentProblem).toEqual(circle);
    expect(runBar.settings).toEqual(aaSettings);
    expect(runBar.paramValues).toEqual({ eps: 0.3 });
    expect({ boxText: editor.boxText, formulaText: editor.formulaText }).toEqual(circle.texts);
    expect(editor.name).toBe('circleEps');
    expect(editor.hasUnsavedEdits).toBe(false);
  });

  it('keeps edits in the editor that have not been used', () => {
    const { editor } = setUp();
    editor.formulaText = 'y <= 2';

    useRunListStore().show('r1');

    expect(editor.currentProblem).toEqual(circle);
    expect(editor.name).toBe('ellipse');
    expect(editor.formulaText).toBe('y <= 2');
    expect(editor.hasUnsavedEdits).toBe(true);
  });

  it('changes nothing while a run is underway', () => {
    const { prover, editor, runBar } = setUp();
    prover.runs.r3 = mkRun('r3', 3, ellipse, {}, iaSettings, 'SolverRunning');
    prover.currentRunId = 'r3';

    expect(useRunListStore().show('r1')).toBe(false);

    expect(prover.currentRunId).toBe('r3');
    expect(editor.currentProblem).toEqual(ellipse);
    expect(runBar.settings).toEqual(iaSettings);
  });
});

describe('whether the shown run can be shown again', () => {
  it('is not while the run bar is as the shown run was started', () => {
    const prover = useProverStore();
    prover.runs = { r1: mkRun('r1', 1, circle, { eps: 0.3 }, aaSettings) };
    const runList = useRunListStore();
    runList.show('r1');
    expect(runList.runBarMatchesShownRun).toBe(true);
  });

  it('is once a parameter value, a setting or the problem has changed, and showing it sets them back', () => {
    const prover = useProverStore();
    prover.runs = { r1: mkRun('r1', 1, circle, { eps: 0.3 }, aaSettings) };
    const runList = useRunListStore();
    const runBar = useRunBarStore();
    runList.show('r1');

    runBar.params[0]!.val = 0.4;
    expect(runList.runBarMatchesShownRun).toBe(false);
    runList.show('r1');
    expect(runBar.paramValues).toEqual({ eps: 0.3 });
    expect(runList.runBarMatchesShownRun).toBe(true);

    runBar.numberOfThreads = 8;
    expect(runList.runBarMatchesShownRun).toBe(false);
    runList.show('r1');
    expect(runList.runBarMatchesShownRun).toBe(true);

    useProblemEditorStore().restoreProblem(ellipse);
    expect(runList.runBarMatchesShownRun).toBe(false);
  });

  it('ignores a setting that the run did not use, such as the terms of affine arithmetic under interval arithmetic', () => {
    const prover = useProverStore();
    prover.runs = { r1: mkRun('r1', 1, circle, { eps: 0.3 }, iaSettings) };
    const runList = useRunListStore();
    const runBar = useRunBarStore();
    runList.show('r1');
    runBar.maxTerms = 50;
    expect(runList.runBarMatchesShownRun).toBe(true);
  });
});
