{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

module Project.LabWorker (labWorker, Question (..), checks) where

import Tidepool.Abort (Abort)
import Control.Monad.Freer (Eff, Member)
import Data.Either (isLeft, isRight)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Project.BranchFold (retire)
import qualified Project.Browse as B
import qualified Project.ExperimentLedger as L
import Project.Inspect (InspectionEffects, settle)
import qualified Project.Lenses as Lens
import qualified Project.Slots as S
import qualified Project.Watchdog as W
import Tidepool.Actors.Exomonad (Actor, Replies)
import Tidepool.Aeson.FromJSON (FromJSON, Result (..), fromJSON)
import Tidepool.Aeson.Value (ToJSON (..))
import Tidepool.Agent.Contract
  ( AgentSpec (..), type (:-), Call, Sync, JsonSchema, defaultSpec, presentWith, syncTool )
import Tidepool.Agent.Reply (RequestScope (..), currentRequest)
import Tidepool.Effects.Core (ContextReadWrite)

newtype Question = Question { question :: Text } deriving Generic
instance FromJSON Question
instance JsonSchema Question
newtype Fold = Fold { hypothesis :: Text } deriving Generic
instance FromJSON Fold
instance JsonSchema Fold
data Complete = Complete { blocker :: Maybe Text } deriving Generic
instance FromJSON Complete
instance JsonSchema Complete
data Search = Search { pattern :: Text, context :: Maybe Int, slot :: Maybe Text } deriving Generic
instance FromJSON Search
instance JsonSchema Search

type Worker = Actor ': InspectionEffects
data Tools input mode = Tools
  { search_text :: mode :- Sync (Call Search (Either Text (S.Page [Text])))
  , browse :: mode :- Sync (Call B.Request (Either Text B.Page))
  , recall_page :: mode :- Sync (Call S.Recall (Either Text Text))
  , run_differential :: mode :- Sync (Call (L.Probe input) L.Response)
  , fold_branch :: mode :- Sync (Call Fold Text)
  , respond :: mode :- Sync (Call Complete Text)
  } deriving Generic

labWorker :: ToJSON input => L.RunnerSpec input obs -> AgentSpec (Tools input) Worker
labWorker plan = defaultSpec
  { specTools = Tools
      (presentWith (either id S.present) $ syncTool "Search a regex in the visible target. Optional context 0–10." $
        \(Search regex linesAround key) ->
          Lens.inspect (Lens.searchText (Lens.Search regex (Just files) Nothing linesAround key)))
      (presentWith (either id S.present) $ syncTool
        ("Open numbered target lines. Paths: " <> T.intercalate ", " files) $
        either (pure . Left) B.readPage . scoped files)
      Lens.recallPage
      (presentWith L.display $ syncTool
        ("Test your hypothesis on a sample. Keep the same hypothesis label for related probes. Each side runs twice in isolation. " <> L.instructions plan)
        runPair)
      (presentWith id $ syncTool
        "Retire an unsupported hypothesis by its exact label after two distinct matching inputs. Keep investigating."
        foldBranch)
      (presentWith id $ syncTool
        "Send {} to settle with the ledger verdict. Optional blocker explains why no experiment could finish."
        finish)
  , afterTurn = Just $ W.watchResults [("run_differential", L.falseLead)] (W.openRequest <> foldNow) }
  where
    files = L.visibleFiles plan
    foldNow = W.exactRule "fold_branch" W.First $ \sample -> case W.signal sample of
      W.Authored "negative" -> Just (W.Advise "Two distinct inputs matched. Use fold_branch with that label to keep a negative receipt while testing a different explanation.")
      _ -> Nothing

scoped :: [Text] -> B.Request -> Either Text B.Request
scoped files request@(B.Request file _ _ _ more) = do
  paths <- mapM Lens.relative (file : [name | B.Range name _ _ <- fromMaybe [] more])
  if all (`elem` files) paths then Right (Lens.byRange request)
    else Left ("Available files: " <> T.intercalate ", " files)

active :: Member Replies e => Eff e (RequestScope L.Ticket L.Finding)
active = currentRequest

runPair :: (ToJSON input, Member Actor e, Member Replies e) => L.Probe input -> Eff e L.Response
runPair input = do
  scope <- active
  case scope of
    RequestUnavailable why -> pure (Left (T.pack (show why)))
    RequestActive _ ticket -> L.measure ticket input

foldBranch :: (Member Actor e, Member Replies e, Member ContextReadWrite e)
           => Fold -> Eff e Text
foldBranch (Fold name) = do
  scope <- active
  case scope of
    RequestUnavailable why -> pure (T.pack (show why))
    RequestActive _ ticket -> do
      history <- L.snapshot ticket
      case L.negatives name history of
        Left why -> pure why
        Right records -> do
          result <- retire evidence (markers records)
          pure $ either id (\n -> "Staged " <> T.pack (show n) <> " matching observations. If you have reproduced a difference, call respond {}. Otherwise keep investigating.") result
  where
    evidence value = case fromJSON value of
      Success (Right entry :: L.Response) -> Just (L.evidence entry)
      _ -> Nothing

-- The ordinal refers to the immutable ledger, whose full job IDs are sent
-- with the final report. Keep reasoning and all other results untouched.
markers :: [L.Evidence] -> [L.Evidence] -> Either Text [(L.Evidence,Text)]
markers records activeResults = case filter (`elem` activeResults) records of
  rows@(a:b:rest) -> Right $
    (a,"Ruled out " <> L.subject a <> " on probes " <> T.intercalate ", " (map (T.pack . show . L.ordinal) rows))
    : (b,"Control and witness matched on these inputs.") : [(row,"") | row <- rest]
  _ -> Left "Folding needs two matching results still open. Previously folded pairs stay retired."

finish :: (Member Actor e, Member Abort e, Member Replies e) => Complete -> Eff e Text
finish (Complete problem) = do
  scope <- active
  case scope of
    RequestUnavailable why -> pure (T.pack (show why))
    RequestActive _ ticket -> do
      history <- L.snapshot ticket
      settle (pure scope) (const (L.answer history problem))

checks :: [(Text,Bool)]
checks =
  [ ("fold the active pair", fmap (map fst) (markers [a,b,c,d] [d,c]) == Right [c,d])
  , ("do not reuse a retired pair", isLeft (markers [a,b,c] [c]))
  , ("ignore a different branch", isLeft (markers [a,b] [a,c,d]))
  , ("visible", isRight (allow "public.py" ["./other.py"]))
  , ("no alternate primary", isLeft (allow "witness.py" []))
  , ("no alternate batched file", isLeft (allow "public.py" ["hidden.py"]))
  , ("no traversal", isLeft (allow "public.py" ["../other.py"]))
  ]
  where
    [a,b,c,d] = [L.Evidence n "branch" (toJSON n) (toJSON True) (toJSON True) False [] | n <- [1..4]]
    allow name also = scoped ["public.py","other.py"] (B.Request name Nothing Nothing Nothing
      (Just [B.Range file Nothing Nothing | file <- also]))
