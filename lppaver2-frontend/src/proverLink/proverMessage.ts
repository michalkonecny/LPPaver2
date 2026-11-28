import type { Box, BoxHash } from '@/boxes/boxes';
import type { EvalInfo } from '@/formulas/evalInfo';
import type { ExprF, ExprHash } from '@/formulas/exprs';
import type { FormF, FormHash } from '@/formulas/forms';
import type { Problem } from '@/problems/problems';
import type { Step } from '@/steps/steps';
import type { Websocket } from 'websocket-ts';

// geting example problems

export type GetExampleProblemsRequest = [];

export type ExampleProblemsResponse = {
  problems: Array<[string, ProblemWithParamSpec]>;
  boxes: Record<BoxHash, Box>;
};

export type ProblemWithParamSpec = {
  problem: Problem;
  paramSpecs: ParamSpec[];
};

export type ParamSpec = {
  paramName: string;
  defaultValue: number;
  minValue: number;
  maxValue: number;
};

// getting formula nodes

export type KeepGettingFormulaNodesRequest = [];

export type NewFormulaNodesResponse = {
  exprs: Record<ExprHash, ExprF<ExprHash>>;
  forms: Record<FormHash, FormF<ExprHash, FormHash>>;
};

// running solver

export type Arithmetic =
  | { tag: 'BallArithmetic'; precision: number }
  | { tag: 'AffineArithmetic'; precision: number; maxTerms: number };

export type RunSolverRequest = {
  runId: string;
  problemName: string;
  paramValues: Record<string, number>;
  arithmetic: Arithmetic;
  useLinearPrune: boolean;
  useSimplexAA: boolean;
  useSimplexAD: boolean;
  giveUpAccuracy: number;
  numberOfThreads: number;
  /** whether to send the steps; if not, the solver runs faster and only stats are sent */
  sendSteps: boolean;
};

export type SolverRunStatusUpdate = {
  runId: string;
  status: RunStatus;
  /** how long the run has taken so far, or in total if the status is SolverFinished */
  timing: RunTiming;
  newSteps: Step[];
  newBoxes: Record<BoxHash, Box>;
  /** how much of the problem's box has been decided so far, sent only when steps are not sent */
  stats: PavingStats | null;
};

/** percentages of the volume of the problem's box */
export type PavingStats = {
  percentInner: number;
  percentOuter: number;
  percentGivenUp: number;
  percentTodo: number;
};

export type RunTiming = {
  /** elapsed wall clock time */
  wallSeconds: number;
  /** CPU time used by the prover process, summed over all its threads */
  cpuSeconds: number;
};

export type RunStatus = 'RequestSent' | 'SolverRunning' | 'SolverFinished';

// getting the evaluation info of a step on demand

export type GetEvalInfoRequest = {
  runId: string;
  /** the problem of the progress step whose evaluation info is requested */
  problem: Problem;
};

export type EvalInfoResponse = {
  runId: string;
  problem: Problem;
  /** null if the run has no progress step for the problem */
  evalInfo: EvalInfo | null;
};

//////////////////////////////
// Overall request and response types

export type ProverRequest =
  | { tag: 'RequestGetExampleProblems'; contents: GetExampleProblemsRequest }
  | { tag: 'RequestKeepGettingFormulaNodes'; contents: KeepGettingFormulaNodesRequest }
  | { tag: 'RequestRunSolver'; contents: RunSolverRequest }
  | { tag: 'RequestGetEvalInfo'; contents: GetEvalInfoRequest };

export type ProverResponse =
  | { tag: 'ResponseExampleProblems'; contents: ExampleProblemsResponse }
  | { tag: 'ResponseNewFormulaNodes'; contents: NewFormulaNodesResponse }
  | { tag: 'ResponseSolverRunStatusUpdate'; contents: SolverRunStatusUpdate }
  | { tag: 'ResponseEvalInfo'; contents: EvalInfoResponse };

export function sendProverRequest(ws: Websocket, request: ProverRequest) {
  ws.send(JSON.stringify(request));
}
