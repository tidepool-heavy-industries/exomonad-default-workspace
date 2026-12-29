{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | Semantic search over retained, line-addressed passages.
module Project.Search
  ( Passage (..), load, passagesQuery, grep, render
  , referDoubts, refereeReceipts
  ) where

import Tidepool.Abort (Abort, tryAs)
import Control.Monad (forM)
import Control.Monad.Freer (Eff, Member)
import Data.List (mapAccumL)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Examples.JevComposedWorkflow (assessEvidence)
import qualified Jev.Operators as J
import Project.EvidencePattern (Evidence (..), EvidenceSelection (..), describeEvidence)
import Tidepool.Actors.Exomonad
  ( AgentRef, Await, Replies, Request, RequestError, ResponseFailure, ResponseResult
  , Watches, defaultRequestOptions, request, settledResponse )
import qualified Tidepool.Command as Cmd
import Tidepool.Effects.Core (Commands, Jev)

data Passage = Passage
  { path :: Text
  , line :: Int
  , body :: Text
  } deriving Show

-- Keep every passage, including its exact address; searches reuse these values.
load :: (Member Commands effects, Member Abort effects, Member Watches effects) => [Text] -> Eff effects (Either Text [Passage])
load paths = do
  files <- forM paths $ \file -> do
    result <- Cmd.quiet (Cmd.run (Cmd.argv ["cat", "--", file]))
    pure $ case Cmd.stdout result of
      Left issue -> Left (file <> ": " <> T.pack (show issue))
      Right text -> Right (snd (mapAccumL (number file) 1 (T.splitOn "\n\n" text)))
  pure (concat <$> sequence files)
  where
    number file start text =
      (start + T.count "\n" text + 2, Passage file start text)

type Assessment p a = (Evidence a, Either J.Doubt (J.Settled p (EvidenceSelection a)))

-- Addresses identify source material. Reusing an address is legitimate when
-- two searches overlap, so let Query assign a separate occurrence to each.
passagesQuery :: Text -> [Passage] -> J.Query [Assessment J.Lenient Passage]
passagesQuery intent = assessEvidence J.lenient intent . map excerpt
  where
    excerpt p = Evidence "passage" (address p) (body p) p

grep :: Member Jev effects => Text -> Either Text [Passage]
  -> Eff effects (Either Text (J.Evaluation [Assessment J.Lenient Passage]))
grep intent = traverse (J.runQuery . passagesQuery intent)

address :: Passage -> Text
address p = path p <> ":" <> T.pack (show (line p))

render :: Either Text (J.Evaluation [Assessment J.Lenient Passage]) -> Text
render (Left err) = err
render (Right evaluation) = case J.result evaluation of
  Left err -> "Jev unavailable: " <> T.pack (show err)
  Right rows -> case concatMap report rows of
    [] -> "No matching passages."
    findings -> T.intercalate "\n\n" findings
  where
    report (row, Left reason) = [evidenceSource row <> " uncertain: " <> J.why reason]
    report (row, Right settled) = case J.settledValue settled of
      Selected hit -> [evidenceSource hit <> "\n" <> evidenceExcerpt hit]
      InsufficientEvidence -> [evidenceSource row <> " needs more context."]
      NoUsefulEvidence -> []

-- The original assessment remains available for widening short excerpts.
-- Only doubtful rows enter this map. Keep even a refused request's idle agent.
referDoubts :: (Member Replies effects, Member Abort effects) => Text -> Map.Map k (Assessment p AgentRef)
  -> Eff effects (Map.Map k (AgentRef, Either RequestError (Request Text)))
referDoubts intent rows = Map.mapMaybe admission <$> J.traverseDoubts submit rows
  where
    submit row reason = tryAs @RequestError $ request @Text (evidenceValue row)
      (T.unlines [intent, describeEvidence row, "Uncertainty: " <> J.why reason]) defaultRequestOptions
    admission (row, Left (_, outcome)) = Just (evidenceValue row, outcome)
    admission (_, Right _) = Nothing

-- Bind admissions before awaiting. An observation error leaves the original
-- handles available for polling, and a terminal failure is local to its key.
refereeReceipts :: Traversable t => t (AgentRef, Either RequestError (Request Text))
  -> Await (t (AgentRef, Either RequestError (Either ResponseFailure (ResponseResult Text))))
refereeReceipts = traverse observe
  where
    observe :: (AgentRef, Either RequestError (Request Text))
      -> Await (AgentRef, Either RequestError (Either ResponseFailure (ResponseResult Text)))
    observe (agent, outcome) = (,) agent <$> traverse (\pending -> settledResponse pending) outcome
