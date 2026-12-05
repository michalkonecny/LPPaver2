module Requests.ValidateProblem
  ( ValidateProblemRequest (..),
    ProblemValidatedResponse (..),
    ValidatedProblem (..),
  )
where

import BranchAndPrune.BranchAndPrune (Problem (..))
import Data.Aeson qualified as A
import Data.Map qualified as Map
import Data.Text (Text)
import GHC.Generics (Generic)
import GHC.Records
import LPPaver2.BranchAndPrune (LPPProblem)
import LPPaver2.ExampleProblems (LPPProblemWithParamSpec (..), ParamSpec)
import LPPaver2.Export ()
import LPPaver2.ProblemText.Parse (Diagnostic (..), ProblemTextResult (..), Severity (..), parseProblemText, wholeTextRange)
import LPPaver2.RealConstraints (Box (..), BoxStore, ExprStore, Form (..), FormStore)
import RequestHandler (IsRequestResponse (..), RequestHandlerInfo (..), aesonOptions)
import ServerState (ProblemCollision (..))
import ServerState qualified
import Prelude

-- | Asks the server to read a problem from the texts of the problem editor.
-- If the texts have no errors, the server adds the problem's box and nodes to its stores,
-- so that a run can then refer to the problem by its hashes.
data ValidateProblemRequest = ValidateProblemRequest
  { -- | chosen by the client and sent back with the response, so that the client can ignore stale responses
    validationId :: String,
    boxText :: Text,
    formulaText :: Text
  }
  deriving (Generic, Show)

data ProblemValidatedResponse = ProblemValidatedResponse
  { validationId :: String,
    -- | errors and warnings about the box text
    boxDiagnostics :: [Diagnostic],
    -- | errors and warnings about the formula text
    formulaDiagnostics :: [Diagnostic],
    -- | the problem, present exactly when there are no errors
    result :: Maybe ValidatedProblem
  }
  deriving (Generic)

-- | A problem read from text and added to the server's stores.
data ValidatedProblem = ValidatedProblem
  { -- | sent as the hashes of its scope and constraint
    problem :: LPPProblem,
    paramSpecs :: [ParamSpec],
    -- | the problem's box, its expression nodes and its formula nodes,
    -- sent here so that the client need not wait for them to arrive by KeepGettingFormulaNodes
    boxes :: BoxStore,
    exprs :: ExprStore,
    forms :: FormStore
  }
  deriving (Generic)

instance IsRequestResponse ValidateProblemRequest where
  type ResponseType ValidateProblemRequest = ProblemValidatedResponse
  handleRequest RequestHandlerInfo {request, modifyState, respond} = do
    response <- case parsed.problem of
      Nothing -> pure $ withResult Nothing []
      Just p -> do
        added <- modifyState $ \state ->
          case ServerState.addProblemChecked p.problem state of
            Left collision -> (state, Left collision)
            Right newState -> (newState, Right ())
        pure $ case added of
          Right () -> withResult (Just (validated p)) []
          Left collision -> withResult Nothing [collisionDiagnostic collision]
    respond response
    where
      parsed = parseProblemText request.boxText request.formulaText
      withResult result extraDiagnostics =
        ProblemValidatedResponse
          { validationId = request.validationId,
            boxDiagnostics = parsed.boxDiagnostics ++ [d | (BoxCollision, d) <- extraDiagnostics],
            formulaDiagnostics = parsed.formulaDiagnostics ++ [d | (FormulaCollision, d) <- extraDiagnostics],
            result
          }
      validated p =
        ValidatedProblem
          { problem = p.problem,
            paramSpecs = p.paramSpecs,
            boxes = Map.singleton p.problem.scope.boxHash p.problem.scope,
            exprs = p.problem.constraint.nodesE,
            forms = p.problem.constraint.nodesF
          }
      collisionDiagnostic collision =
        ( collision,
          Diagnostic
            { severity = SeverityError,
              range = wholeTextRange $ case collision of
                BoxCollision -> request.boxText
                FormulaCollision -> request.formulaText,
              message = "a hash of this problem equals that of a different problem the server already has; please report this as a bug"
            }
        )

instance A.FromJSON ValidateProblemRequest where
  parseJSON = A.genericParseJSON aesonOptions

instance A.ToJSON ValidatedProblem where
  toEncoding = A.genericToEncoding aesonOptions

instance A.ToJSON ProblemValidatedResponse where
  toEncoding = A.genericToEncoding aesonOptions
