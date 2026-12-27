{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A worker supplies a typed witness. The controller checks it against
-- the original number and computes the statement saved for the owner.
--
-- @
-- import qualified Project.Investigations as I
-- import qualified Project.InvestigationsExamples as IE
-- import qualified Project.Jig as Jig
-- Right coins <- I.start me "coins" [IE.coins Jig.flashHigh 95]
-- @
--
-- In later cells use @I.status coins@ and @I.harvest coins@. To end the
-- investigation early, @I.stop coins@ requests cancellation. Read status
-- again for release receipts. Once terminal, @I.close coins@ keeps the
-- snapshot. Only @I.discard coins@ explicitly forgets the live findings.
module Project.InvestigationsExamples (coins, Change (..), verifyChange) where

import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import qualified Project.Investigations as I
import Tidepool.Aeson (FromJSON, ToJSON)
import qualified Tidepool.Agent.Contract as A
import Tidepool.Actors.Exomonad (KnownFamily, Model)

data Change = Change { quarters :: Int, dimes :: Int }
  deriving (Eq, Show, Generic, FromJSON, ToJSON, A.JsonSchema)

coins :: KnownFamily modelFamily => Model modelFamily -> Int -> I.Worker modelFamily
coins model cents = I.witnessWorker model
  "Submit the counts of quarters and dimes. A refusal leaves the question open."
  ("Make " <> T.pack (show cents) <> " cents using quarters and dimes. Use submit, then finish.")
  (verifyChange cents)

verifyChange :: Int -> Change -> Either Text Text
verifyChange cents (Change q d)
  | q >= 0 && d >= 0 && 25 * toInteger q + 10 * toInteger d == toInteger cents =
      Right (T.pack (show q) <> " quarters and " <> T.pack (show d) <> " dimes make "
          <> T.pack (show cents) <> " cents.")
  | otherwise = Left "Counts must be nonnegative and add up to the requested amount."
