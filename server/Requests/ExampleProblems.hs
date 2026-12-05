module Requests.ExampleProblems
  ( GetExampleProblemsRequest (..),
    ExampleProblemsResponse (..),
    ProblemTexts (..),
  )
where

import BranchAndPrune.BranchAndPrune (Problem (..))
import Data.Aeson qualified as A
import Data.Map qualified as Map
import Data.Text (Text)
import GHC.Generics (Generic)
import GHC.Records
import LPPaver2.ExampleProblems (LPPProblemWithParamSpec (..), exampleProblemsList)
import LPPaver2.Export ()
import LPPaver2.ProblemText.Print (printBox, printForm)
import LPPaver2.RealConstraints.Boxes (BoxStore)
import RequestHandler (IsRequestResponse (..), RequestHandlerInfo (..), aesonOptions)
import ServerState (ServerState (..))
import ServerState qualified
import Prelude

data GetExampleProblemsRequest = GetExampleProblemsRequest
  deriving (Generic, Show)

data ExampleProblemsResponse = ExampleProblemsResponse
  { problems :: [(String, LPPProblemWithParamSpec)],
    boxes :: BoxStore,
    -- | each example problem as the texts of the problem editor, by the problem's name
    texts :: Map.Map String ProblemTexts
  }
  deriving (Generic)

-- | A problem as the two texts of the problem editor.
data ProblemTexts = ProblemTexts
  { boxText :: Text,
    formulaText :: Text
  }
  deriving (Generic)

instance IsRequestResponse GetExampleProblemsRequest where
  type ResponseType GetExampleProblemsRequest = ExampleProblemsResponse
  handleRequest RequestHandlerInfo {modifyState, respond} = do
    putStrLn "handling GetExampleProblemsRequest"
    newState <- modifyState $ \state ->
      let newState = ServerState.addBoxes scopes $ ServerState.addForms problemForms state
       in (newState, newState)
    putStrLn "sending ExampleProblemsResponse"
    respond $ ExampleProblemsResponse {problems = problems, boxes = newState.boxes, texts}
    where
      problems = exampleProblemsList
      scopes = map (\(_, p) -> p.problem.scope) problems
      problemForms = map (\(_, p) -> p.problem.constraint) problems
      texts =
        Map.fromList
          [ (name, ProblemTexts {boxText = printBox p.problem.scope p.paramSpecs, formulaText = printForm p.problem.constraint})
            | (name, p) <- problems
          ]

instance A.FromJSON GetExampleProblemsRequest where
  parseJSON = A.genericParseJSON aesonOptions

instance A.ToJSON ExampleProblemsResponse where
  toEncoding = A.genericToEncoding aesonOptions

instance A.ToJSON ProblemTexts where
  toEncoding = A.genericToEncoding aesonOptions
