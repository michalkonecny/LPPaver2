{-# OPTIONS_GHC -Wno-partial-fields #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use if" #-}

module Requests.RunSolver
  ( RunSolverRequest (..),
    Arithmetic (..),
    SolverRunStatus (..),
    SolverRunStatusUpdate (..),
  )
where

import AERN2.MP qualified as MP
import AERN2.MP.Affine (MPAffine (..), MPAffineConfig (..))
import BranchAndPrune.BranchAndPrune qualified as BP
import Control.Concurrent (forkIOWithUnmask, killThread, threadDelay)
import Control.Exception (bracket, evaluate, finally)
import Control.Monad (forM, forM_, when)
import Control.Monad.IO.Unlift (MonadIO (liftIO))
import Control.Monad.Logger (runStdoutLoggingT)
import Data.Aeson qualified as A
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Map qualified as Map
import Data.List qualified as List
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import GHC.Clock (getMonotonicTime)
import GHC.Generics (Generic)
import GHC.Records
import LPPaver2.BranchAndPrune (LPPBPParams (..), LPPProblem, LPPPruningMethod (..), LPPStep, getStepBoxes, lppBranchAndPrune)
import LPPaver2.ExampleProblems (substituteParams)
import LPPaver2.Export ()
import LPPaver2.RealConstraints (Box (..), Box_ (..), BoxHash (..), EvalArithmetic (..), EvaluatedForm, formFromStores, formVariables)
import LPPaver2.RealConstraints.Boxes (BoxStore, boxAreaD, boxesAreaD)
import MixedTypesNumPrelude (convert, convertExactly)
import RequestHandler (HandlerContinuation (..), IsRequestResponse (..), ModifyState, RequestHandlerInfo (..), aesonOptions)
import ProblemRef (ProblemRef (..))
import ServerState (LPPStepNoEvalInfo, PavingStats (..), RunID (..), RunTiming (..), ServerState (..))
import ServerState qualified
import System.CPUTime (getCPUTime)
import System.IO.Unsafe (unsafePerformIO)
import Prelude

data Arithmetic
  = BallArithmetic {precision :: Integer}
  | AffineArithmetic {precision :: Integer, maxTerms :: Int}
  deriving (Generic, Show)

getEvalArithmetic :: Arithmetic -> EvalArithmetic
getEvalArithmetic (BallArithmetic {precision}) =
  EvalArithmeticMPBall {sampleBall = MP.mpBallP (MP.prec precision) (0 :: Integer)}
getEvalArithmetic (AffineArithmetic {precision, maxTerms}) =
  EvalArithmeticAffine
    { sampleAffine =
        MPAffine
          { config = MPAffineConfig {maxTerms = maxTerms, precision = precision},
            centre = convertExactly (0 :: Integer),
            errTerms = Map.empty
          }
    }

data RunSolverRequest = RunSolverRequest
  { runId :: RunID,
    -- | The problem, by the hashes of its scope and constraint.
    -- The server must have the box and the formula's nodes, from the example problems or from a ValidateProblemRequest.
    problem :: ProblemRef,
    -- | The values of the problem's parameters, which are added to its scope.
    paramValues :: Map.Map String Double,
    arithmetic :: Arithmetic,
    useLinearPrune :: Bool,
    useSimplexAA :: Bool,
    useSimplexAD :: Bool,
    giveUpAccuracy :: Double,
    numberOfThreads :: Int,
    -- | Whether to record the steps and send them to the client.
    -- If not, the solver only keeps track of how much of the problem's box it has decided
    -- and the client gets only that, as stats.
    sendSteps :: Bool
  }
  deriving (Generic, Show)

-- | SolverFailed means that the solver did not start, with the reason in the update's failure field.
data SolverRunStatus = SolverRunning | SolverFinished | SolverFailed
  deriving (Generic, Show)

data SolverRunStatusUpdate = SolverRunStatusUpdate
  { runId :: RunID,
    status :: SolverRunStatus,
    -- | How long the run has taken so far, or how long it took in total if the status is SolverFinished.
    timing :: RunTiming,
    -- | The steps come without evaluation info, clients get it on demand using GetEvalInfoRequest.
    newSteps :: [LPPStepNoEvalInfo],
    newBoxes :: BoxStore,
    -- | How much of the problem's box has been decided so far.
    -- Sent only when steps are not sent, since otherwise clients compute it from the steps.
    stats :: Maybe PavingStats,
    -- | Why the solver did not start, when the status is SolverFailed.
    failure :: Maybe String
  }
  deriving (Generic)

instance IsRequestResponse RunSolverRequest where
  type ResponseType RunSolverRequest = SolverRunStatusUpdate
  handleRequest info@RequestHandlerInfo {request, stateOnRequest, respond} =
    case resolveProblem request stateOnRequest of
      Left reason -> do
        putStrLn $ "Solver run " ++ show request.runId ++ " failed: " ++ reason
        respond $
          SolverRunStatusUpdate
            { runId = request.runId,
              status = SolverFailed,
              timing = RunTiming {wallSeconds = 0, cpuSeconds = 0},
              newSteps = [],
              newBoxes = Map.empty,
              stats = Nothing,
              failure = Just reason
            }
      Right problem -> runSolver info problem

-- | The problem of a run request, with its parameter values added to its scope,
-- or why it cannot be run.
resolveProblem :: RunSolverRequest -> ServerState -> Either String LPPProblem
resolveProblem request state = do
  scope <- case Map.lookup request.problem.scope state.boxes of
    Just box -> Right box
    Nothing -> Left (missing ("box " ++ show request.problem.scope.unBoxHash))
  constraint <- either (Left . missing) Right $ formFromStores state.exprs state.forms request.problem.constraint
  let problem = substituteParams (BP.Problem {scope, constraint}) (Map.map convert request.paramValues)
      withoutValue = Set.toList (formVariables constraint `Set.difference` Map.keysSet problem.scope.box_.varDomains)
  case withoutValue of
    [] -> Right problem
    _ -> Left ("no value for " ++ List.intercalate ", " withoutValue)
  where
    missing what = "the server does not have the problem's " ++ what ++ "; it may have been restarted since the problem was validated"

runSolver :: RequestHandlerInfo RunSolverRequest -> LPPProblem -> IO ()
runSolver RequestHandlerInfo {request, modifyState, respond, addStateChangeHandler, isConnectionClosed} problem = do
    stateAtStart <- modifyState $ \state -> let newState = ServerState.startRun runId state in (newState, newState)
    -- Without steps, the solver only adds up the volumes it decides.
    maybeVolumesRef <- case request.sendSteps of
      True -> pure Nothing
      False -> Just <$> newIORef mempty
    let readStats = forM maybeVolumesRef $ \volumesRef -> toPavingStats rootVolume <$> readIORef volumesRef
    -- start measuring the run's wall clock and CPU time
    getTimingSoFar <- startTiming
    -- report solver has started
    timingAtStart <- getTimingSoFar
    statsAtStart <- readStats
    respond $ SolverRunStatusUpdate {runId, status = SolverRunning, timing = timingAtStart, newSteps = [], newBoxes = Map.empty, stats = statsAtStart, failure = Nothing}
    -- the publisher thread will report progress, coalescing steps reported in quick succession
    addStateChangeHandler stateAtStart (progressHandler getTimingSoFar)

    -- run the solver with our steps controller
    -- whatever happens, mark the run as finished so that the publisher reports any remaining steps and then that the solver has finished
    -- the run's duration is taken here, when the solver stops, not when the publisher gets round to reporting it
    let finishRun = do
          finalTiming <- getTimingSoFar
          finalStats <- readStats
          modifyState $ \state -> (ServerState.setRunStats runId finalStats (ServerState.finishRun runId finalTiming state), ())
        (stepsController, withStatsPublisher) = case maybeVolumesRef of
          -- accummulates steps and boxes in the server state
          Nothing -> (lppStepsController runId modifyState, id)
          -- the solver threads only update the volumes, a separate thread copies them to the server state now and then
          Just volumesRef -> (lppVolumesController volumesRef, whileRunning (publishStats readStats Nothing))
    flip finally finishRun $ withStatsPublisher $ do
      result <- runStdoutLoggingT $ do
        lppBranchAndPrune
          ( LPPPruningMethod
              { evalArithmetic = getEvalArithmetic request.arithmetic,
                useLinearPrune = request.useLinearPrune,
                useSimplexAA = request.useSimplexAA,
                useSimplexAD = request.useSimplexAD,
                giveUpAccuracy = convert request.giveUpAccuracy
              }
          )
          stepsController
          params
      forM_ result.aborted $ \reason ->
        putStrLn $ "Solver run " ++ show runId ++ " aborted: " ++ reason
    where
      runId = request.runId
      params = (mkParams request problem) {shouldAbort = abortWhen isConnectionClosed "client disconnected"}
      rootVolume = boxAreaD params.problem.scope
      publishStats readStats lastStats = do
        threadDelay statsPublishIntervalMicroseconds
        stats <- readStats
        when (stats /= lastStats) $
          modifyState $ \state -> (ServerState.setRunStats runId stats state, ())
        publishStats readStats stats
      progressHandler getTimingSoFar oldState newState = do
        let newSteps = ServerState.getNewRunSteps runId oldState newState
            newBoxes = Map.unions (map getStepBoxes newSteps)
            stats = ServerState.getRunStats runId newState
            statsChanged = stats /= ServerState.getRunStats runId oldState
        timingSoFar <- getTimingSoFar
        when (not (null newSteps) || statsChanged) $
          respond $
            SolverRunStatusUpdate {runId, status = SolverRunning, timing = timingSoFar, newSteps, newBoxes, stats, failure = Nothing}
        case ServerState.isRunFinished runId newState of
          True -> do
            let finalTiming = fromMaybe timingSoFar (ServerState.getRunFinalTiming runId newState)
            respond $ SolverRunStatusUpdate {runId, status = SolverFinished, timing = finalTiming, newSteps = [], newBoxes = Map.empty, stats, failure = Nothing}
            pure RemoveHandler
          False -> pure KeepHandler

-- | How often the stats of a run without steps are copied to the server state, ie offered to the publisher.
statsPublishIntervalMicroseconds :: Int
statsPublishIntervalMicroseconds = 200000

-- | Run the given action in a separate thread while the body runs, stopping it when the body finishes.
-- After this returns, the action no longer runs.
whileRunning :: IO () -> IO a -> IO a
whileRunning action body =
  -- bracket masks async exceptions while forking, which the new thread would inherit, so unmask them for it
  bracket (forkIOWithUnmask (\unmask -> unmask action)) killThread (const body)

-- | Start a stopwatch, returning an action that reads the wall clock and CPU time elapsed since.
-- The CPU time is that of the whole process, ie summed over all threads.
startTiming :: IO (IO RunTiming)
startTiming = do
  wallStart <- getMonotonicTime
  cpuStart <- getCPUTime
  pure $ do
    wallNow <- getMonotonicTime
    cpuNow <- getCPUTime
    pure $
      RunTiming
        { wallSeconds = wallNow - wallStart,
          cpuSeconds = fromIntegral (cpuNow - cpuStart) / 1e12 -- getCPUTime is in picoseconds
        }

lppStepsController :: (MonadIO m) => RunID -> ModifyState () -> BP.StepsController m (LPPStep EvaluatedForm)
lppStepsController runId modifyState =
  BP.StepsController {reportStep}
  where
    -- only record the step; sending it to the client is done by the publisher thread
    reportStep step = liftIO $ do
      -- Force the step's boxes here, in the solver thread, before taking the state lock.
      -- Pruning and splitting are lazy and would otherwise be evaluated inside modifyState,
      -- ie while holding the lock, which would serialise the solver threads.
      stepBoxes <- evaluate (getStepBoxes step)
      modifyState $ \state -> (ServerState.addNewSteps runId [step] stepBoxes state, ())

-- | The volumes of the parts of the problem's box that the solver has decided so far,
-- up to the constant factor of 'boxAreaD'.
data DecidedVolumes = DecidedVolumes
  { volumeInner :: !Double,
    volumeOuter :: !Double,
    volumeGivenUp :: !Double
  }

instance Semigroup DecidedVolumes where
  v1 <> v2 =
    DecidedVolumes
      { volumeInner = v1.volumeInner + v2.volumeInner,
        volumeOuter = v1.volumeOuter + v2.volumeOuter,
        volumeGivenUp = v1.volumeGivenUp + v2.volumeGivenUp
      }

instance Monoid DecidedVolumes where
  mempty = DecidedVolumes {volumeInner = 0, volumeOuter = 0, volumeGivenUp = 0}

-- | The volumes a step decides, counted the same way as the clients count them from the steps.
getStepDecidedVolumes :: LPPStep info -> DecidedVolumes
getStepDecidedVolumes step = case step of
  BP.ProgressStep {progressPaving} ->
    mempty {volumeInner = boxesAreaD progressPaving.inner, volumeOuter = boxesAreaD progressPaving.outer}
  BP.GiveUpOnProblemStep {problem} ->
    mempty {volumeGivenUp = boxAreaD problem.scope}
  _ -> mempty

toPavingStats :: Double -> DecidedVolumes -> PavingStats
toPavingStats rootVolume DecidedVolumes {volumeInner, volumeOuter, volumeGivenUp} =
  PavingStats
    { percentInner = percent volumeInner,
      percentOuter = percent volumeOuter,
      percentGivenUp = percent volumeGivenUp,
      percentTodo = percent (rootVolume - (volumeInner + volumeOuter + volumeGivenUp))
    }
  where
    -- avoid NaN, which JSON cannot represent, for a box without volume
    percent volume = case rootVolume > 0 of
      True -> 100 * volume / rootVolume
      False -> 0

-- | A steps controller for runs without steps: it does not record the steps, only adds up the volumes they decide.
-- This is a single atomic update that never waits for the server state lock.
lppVolumesController :: (MonadIO m) => IORef DecidedVolumes -> BP.StepsController m (LPPStep EvaluatedForm)
lppVolumesController volumesRef =
  BP.StepsController {reportStep}
  where
    reportStep step = liftIO $ do
      -- Compute the volumes here, outside the atomic update, so that it is not retried on contention.
      stepVolumes <- evaluate (getStepDecidedVolumes step)
      atomicModifyIORef' volumesRef $ \volumes -> (volumes <> stepVolumes, ())

-- | Turn an IO condition into a B&P shouldAbort function.
-- The B&P engine requires a pure function, so we read the condition with unsafePerformIO.
-- This is safe because reading a flag has no side effects and a stale value only delays the abort by a step.
-- NOINLINE and the dependency on the paving argument ensure the condition is re-read on every call
-- instead of being floated out and evaluated only once.
{-# NOINLINE abortWhen #-}
abortWhen :: IO Bool -> String -> paving -> Maybe String
abortWhen condition reason paving =
  unsafePerformIO $ do
    shouldAbort <- paving `seq` condition
    pure $ case shouldAbort of
      True -> Just reason
      False -> Nothing

mkParams :: RunSolverRequest -> LPPProblem -> LPPBPParams
mkParams request problem =
  LPPBPParams
    { problem,
      maxThreads = request.numberOfThreads,
      giveUpAccuracy = convert request.giveUpAccuracy,
      shouldAbort = const Nothing,
      shouldLog = False
    }


instance A.FromJSON RunSolverRequest where
  parseJSON = A.genericParseJSON aesonOptions

instance A.FromJSON Arithmetic where
  parseJSON = A.genericParseJSON aesonOptions

instance A.ToJSON SolverRunStatus where
  toEncoding = A.genericToEncoding aesonOptions

instance A.ToJSON SolverRunStatusUpdate where
  toEncoding = A.genericToEncoding aesonOptions
