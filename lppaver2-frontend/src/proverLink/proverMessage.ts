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
  /** each example problem as the texts of the problem editor, by the problem's name */
  texts: Record<string, ProblemTexts>;
};

/** a problem as the two texts of the problem editor */
export type ProblemTexts = {
  boxText: string;
  formulaText: string;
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
  /** the problem by its hashes; the prover must have it, from the example problems or a validation */
  problem: Problem;
  /** the values of the problem's parameters */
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
  /** why the solver did not start, when the status is SolverFailed */
  failure: string | null;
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

export type RunStatus = 'RequestSent' | 'SolverRunning' | 'SolverFinished' | 'SolverFailed';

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

// reading a problem from the texts of the problem editor

export type ValidateProblemRequest = {
  /** sent back with the response, so that stale responses can be ignored */
  validationId: string;
  boxText: string;
  formulaText: string;
};

export type ProblemValidatedResponse = {
  validationId: string;
  boxDiagnostics: Diagnostic[];
  formulaDiagnostics: Diagnostic[];
  /** present exactly when there are no errors */
  result: ValidatedProblem | null;
};

export type ValidatedProblem = {
  problem: Problem;
  paramSpecs: ParamSpec[];
  /** the problem's box and nodes, so that they need not arrive by KeepGettingFormulaNodes first */
  boxes: Record<BoxHash, Box>;
  exprs: Record<ExprHash, ExprF<ExprHash>>;
  forms: Record<FormHash, FormF<ExprHash, FormHash>>;
};

export type Diagnostic = {
  severity: 'SeverityError' | 'SeverityWarning';
  range: SourceRange;
  message: string;
};

/**
 * A range of characters, end exclusive. Offsets count characters (code points) from 0,
 * lines and columns count from 1.
 */
export type SourceRange = {
  startOffset: number;
  endOffset: number;
  startLine: number;
  startColumn: number;
  endLine: number;
  endColumn: number;
};

//////////////////////////////
// Overall request and response types

export type ProverRequest =
  | { tag: 'RequestGetExampleProblems'; contents: GetExampleProblemsRequest }
  | { tag: 'RequestKeepGettingFormulaNodes'; contents: KeepGettingFormulaNodesRequest }
  | { tag: 'RequestRunSolver'; contents: RunSolverRequest }
  | { tag: 'RequestGetEvalInfo'; contents: GetEvalInfoRequest }
  | { tag: 'RequestValidateProblem'; contents: ValidateProblemRequest };

export type ProverResponse =
  | { tag: 'ResponseExampleProblems'; contents: ExampleProblemsResponse }
  | { tag: 'ResponseNewFormulaNodes'; contents: NewFormulaNodesResponse }
  | { tag: 'ResponseSolverRunStatusUpdate'; contents: SolverRunStatusUpdate }
  | { tag: 'ResponseEvalInfo'; contents: EvalInfoResponse }
  | { tag: 'ResponseProblemValidated'; contents: ProblemValidatedResponse };

export function sendProverRequest(ws: Websocket, request: ProverRequest) {
  ws.send(JSON.stringify(request));
}
