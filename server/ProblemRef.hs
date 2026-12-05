module ProblemRef
  ( ProblemRef (..),
  )
where

import Data.Aeson qualified as A
import Data.Aeson.Types qualified as A
import Data.Text qualified as T
import Data.Text.Read qualified as T
import GHC.Generics (Generic)
import LPPaver2.Export ()
import LPPaver2.RealConstraints (BoxHash (..), FormHash (..))
import RequestHandler (aesonOptions)
import Prelude

-- | A problem identified by the hashes of its scope and constraint, as problems are sent to clients.
data ProblemRef = ProblemRef
  { scope :: BoxHash,
    constraint :: FormHash
  }
  deriving (Generic)

instance Show ProblemRef where
  show (ProblemRef {scope = BoxHash scopeH, constraint = FormHash constraintH}) =
    "ProblemRef {scope = " ++ show scopeH ++ ", constraint = " ++ show constraintH ++ "}"

-- | Hashes are sent to clients as decimal strings (see LPPaver2.Export), this is the inverse.
parseHash :: T.Text -> A.Parser Int
parseHash t = case T.signed T.decimal t of
  Right (n, rest) | T.null rest -> pure n
  _ -> A.parseFail ("not a hash: " ++ T.unpack t)

instance A.FromJSON BoxHash where
  parseJSON = A.withText "BoxHash" (fmap BoxHash . parseHash)

instance A.FromJSON FormHash where
  parseJSON = A.withText "FormHash" (fmap FormHash . parseHash)

instance A.FromJSON ProblemRef where
  parseJSON = A.genericParseJSON aesonOptions

instance A.ToJSON ProblemRef where
  toEncoding = A.genericToEncoding aesonOptions
