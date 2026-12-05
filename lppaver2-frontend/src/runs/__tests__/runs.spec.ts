import { describe, expect, it } from 'vitest';
import type { Box, BoxHash, VarDomains } from '@/boxes/boxes';
import type { RunStatus } from '@/proverLink/proverMessage';
import type { Step } from '@/steps/steps';
import {
  anyUnderway,
  isUnderway,
  newestFirst,
  paramValuesSummary,
  pavingStatsFromSteps,
  rootScopeOfSteps,
  settingsSummary,
  shownSteps,
  type RunSettings,
} from '../runs';

const settings: RunSettings = {
  arithmetic: { tag: 'BallArithmetic', precision: 100 },
  useLinearPrune: true,
  useSimplexAA: false,
  useSimplexAD: false,
  giveUpAccuracy: 0.01,
  numberOfThreads: 1,
  sendSteps: true,
};

describe('isUnderway and anyUnderway', () => {
  it('count a run as underway from the request until it finishes or fails', () => {
    const statuses: RunStatus[] = [
      'RequestSent',
      'SolverRunning',
      'SolverFinished',
      'SolverFailed',
    ];
    expect(statuses.map(isUnderway)).toEqual([true, true, false, false]);
  });

  it('find a run underway among others', () => {
    expect(anyUnderway([])).toBe(false);
    expect(anyUnderway([{ status: 'SolverFinished' }, { status: 'SolverFailed' }])).toBe(false);
    expect(anyUnderway([{ status: 'SolverFinished' }, { status: 'SolverRunning' }])).toBe(true);
  });
});

describe('newestFirst', () => {
  it('orders runs by decreasing sequence number', () => {
    const runs = [{ seq: 2 }, { seq: 3 }, { seq: 1 }];
    expect(newestFirst(runs).map((r) => r.seq)).toEqual([3, 2, 1]);
  });

  it('does not change its argument', () => {
    const runs = [{ seq: 1 }, { seq: 2 }];
    newestFirst(runs);
    expect(runs.map((r) => r.seq)).toEqual([1, 2]);
  });
});

describe('settingsSummary', () => {
  it('summarises interval arithmetic with linear pruning and one thread', () => {
    expect(settingsSummary(settings)).toBe('IA p100 · linear · max box 0.01 · 1 thread');
  });

  it('summarises affine arithmetic with every pruning method and several threads', () => {
    const s: RunSettings = {
      ...settings,
      arithmetic: { tag: 'AffineArithmetic', precision: 200, maxTerms: 10 },
      useSimplexAA: true,
      useSimplexAD: true,
      giveUpAccuracy: 0.001,
      numberOfThreads: 4,
    };
    expect(settingsSummary(s)).toBe(
      'AA p200 t10 · linear, simplex AA, simplex AD · max box 0.001 · 4 threads',
    );
  });

  it('says when there is no pruning', () => {
    expect(settingsSummary({ ...settings, useLinearPrune: false })).toBe(
      'IA p100 · no pruning · max box 0.01 · 1 thread',
    );
  });
});

describe('paramValuesSummary', () => {
  it('lists the values in order', () => {
    expect(paramValuesSummary({ eps: 0.1, k: 2 })).toBe('eps = 0.1, k = 2');
  });

  it('is empty without parameters', () => {
    expect(paramValuesSummary({})).toBe('');
  });
});

function mkBox(boxHash: BoxHash, varDomains: VarDomains): Box {
  const vars = Object.keys(varDomains);
  return { boxHash, box_: { varDomains, splitOrder: vars, volumeVars: vars } };
}

// the root box [0, 4] x [0, 1], split into four boxes of width 1
const boxes: Record<BoxHash, Box> = {
  root: mkBox('root', { x: { l: 0, u: 4 }, y: { l: 0, u: 1 } }),
  ...Object.fromEntries(
    [0, 1, 2, 3].map((i) => [
      `b${i}`,
      mkBox(`b${i}`, { x: { l: i, u: i + 1 }, y: { l: 0, u: 1 } }),
    ]),
  ),
};
const getBox = (h: BoxHash) => boxes[h]!;

function progress(scope: BoxHash, inner: BoxHash[], outer: BoxHash[]): Step {
  return {
    tag: 'ProgressStep',
    problem: { scope, constraint: 'f' },
    progressPaving: { scope, inner: { boxes: inner }, outer: { boxes: outer }, undecided: [] },
  };
}

const steps: Step[] = [
  { tag: 'InitStep', problem: { scope: 'root', constraint: 'f' } },
  progress('b0', ['b0'], []),
  progress('b1', [], ['b1']),
  { tag: 'GiveUpOnProblemStep', problem: { scope: 'b2', constraint: 'f' } },
  { tag: 'DoneStep' },
];

describe('pavingStatsFromSteps', () => {
  it('gives the percentages of the root box that the steps decide', () => {
    expect(pavingStatsFromSteps(boxes.root!, steps, getBox)).toEqual({
      percentInner: 25,
      percentOuter: 25,
      percentGivenUp: 25,
      percentTodo: 25,
    });
  });

  it('gives 0 rather than NaN for a root box without volume', () => {
    const flat = mkBox('flat', { x: { l: 1, u: 1 } });
    expect(pavingStatsFromSteps(flat, [], getBox)).toEqual({
      percentInner: 0,
      percentOuter: 0,
      percentGivenUp: 0,
      percentTodo: 0,
    });
  });
});

describe('shownSteps and rootScopeOfSteps', () => {
  it('leave out the InitStep and the DoneStep', () => {
    expect(shownSteps(steps).map((s) => s.tag)).toEqual([
      'ProgressStep',
      'ProgressStep',
      'GiveUpOnProblemStep',
    ]);
  });

  it('take the root scope from the first step with a problem', () => {
    expect(rootScopeOfSteps(steps)).toBe('root');
    expect(rootScopeOfSteps([{ tag: 'DoneStep' }])).toBeNull();
  });
});
