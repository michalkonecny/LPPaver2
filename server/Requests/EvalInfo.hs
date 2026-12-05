module Requests.EvalInfo
  ( GetEvalInfoRequest (..),
    EvalInfoResponse (..),
  )
where

import Data.Aeson qualified as A
import GHC.Generics (Generic)
import GHC.Records
import LPPaver2.Export ()
import LPPaver2.RealConstraints (EvaluatedForm)
import ProblemRef (ProblemRef (..))
import RequestHandler (IsRequestResponse (..), RequestHandlerInfo (..), aesonOptions)
import ServerState (RunID (..))
import ServerState qualified
import Prelude

-- | Asks for the evaluation info of the progress step that solved the given problem in the given run.
data GetEvalInfoRequest = GetEvalInfoRequest
  { runId :: RunID,
    problem :: ProblemRef
  }
  deriving (Generic, Show)

data EvalInfoResponse = EvalInfoResponse
  { runId :: RunID,
    problem :: ProblemRef,
    -- | Nothing if the run has no progress step for the problem.
    evalInfo :: Maybe EvaluatedForm
  }
  deriving (Generic)

instance IsRequestResponse GetEvalInfoRequest where
  type ResponseType GetEvalInfoRequest = EvalInfoResponse
  handleRequest RequestHandlerInfo {request, stateOnRequest, respond} =
    respond $ EvalInfoResponse {runId, problem, evalInfo}
    where
      runId = request.runId
      problem = request.problem
      evalInfo = ServerState.lookupEvalInfo runId (problem.scope, problem.constraint) stateOnRequest

instance A.FromJSON GetEvalInfoRequest where
  parseJSON = A.genericParseJSON aesonOptions

instance A.ToJSON EvalInfoResponse where
  toEncoding = A.genericToEncoding aesonOptions
