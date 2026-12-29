{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Project.Cartographer (Mapping, Tools, cartographerSpec, checks) where

import Control.Monad.Freer (Eff, Member)
import Data.Either (isLeft, isRight)
import qualified Data.Map.Strict as Map
import Data.List (sort)
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import qualified Project.BoundaryLedger as B
import Project.CrossReferences (References, references, wireIndex)
import qualified Project.InspectionBudget as Budget
import Project.Inspect (InspectionEffects, Inspecting, settle)
import qualified Project.Lenses as L
import qualified Project.Receipt as Receipt
import qualified Project.Watchdog as W
import qualified Tidepool.Actor.Record as R
import Tidepool.Actors.Exomonad
  ( tryAs, RequestError, SpawnError
  , AgentLaunch, Actor, Workspace(SameDir), Replies, defaultRequestOptions, settledResponse,
    await, request, SpawnOptions(spawnLabel), SpawnContext(FreshCtx), defaultSpawnOptions,
    spawnSubagent )
import Tidepool.Aeson.FromJSON (FromJSON, Result(..), decode, fromJSON)
import Tidepool.Aeson.Value (Value(..), ToJSON, object, (.=))
import Tidepool.Agent.Contract
  ( AgentSpec (..), type (:-), Call, Sync, JsonSchema (..), defaultSpec, presentWith
  , syncTool, raiseContextOrdered, ContextOrderedEffects, compileInstalledTools
  , declarations, ToolDeclaration(..), ToolSchedule(..) )
import Tidepool.Agent.Reply (RequestScope (..), currentRequest)
import Tidepool.Effects.Core
  ( Reflect, ResultReference(..), ConversationTurn(..), ConversationTurnState(..), TurnItem(..)
  , reflect, inspectResult )
import Tidepool.Model (KnownFamily, Model, SpawnAgent)

data Survey = Survey
  { question :: Text, producerSeed :: Maybe Text, consumerSeed :: Maybe Text
  , followFrontier :: Maybe Bool } deriving Generic
instance FromJSON Survey
instance JsonSchema Survey

data Report = Report { launched :: Bool, joined :: Bool, summary :: Text } deriving Generic
instance FromJSON Report
instance ToJSON Report
instance JsonSchema Report

type Scouting = Actor ': InspectionEffects
type Mapping f e =
  (KnownFamily f, Inspecting e, Member Actor e, Member AgentLaunch e, Member Replies e, Member (SpawnAgent f) e)

data Tools mode = Tools
  { inspection :: L.Inspection mode
  , cross :: References mode
  , map_boundary :: mode :- Sync (Call Survey Report) } deriving Generic
data Scout mode = Scout
  { lookupFiles :: L.Inspection mode
  , lookupSites :: References mode
  , file_seam :: mode :- Sync (Call B.Finding Text) } deriving Generic

-- | Give this lead a dedicated checkout of the revision to inspect. Its
-- read-only scouts share that directory so the lead can recheck each
-- citation against the same resolved path and content version.
cartographerSpec :: Mapping f e => Model f -> AgentSpec Tools e
cartographerSpec model = defaultSpec
  { specTools = Tools (L.inspectionWith L.ByRange lead) (references lead) $ presentWith summary $ syncTool
      "Launch independent producer and consumer scouts with the question. Optional seeds name a starting clue per side. One unresolved frontier gets a targeted follow-up unless followFrontier=false. After a join use up to two browse batches."
      (raiseContextOrdered . mapSeam model)
  , afterTurn = Just (W.watchWith (advice "finish_map" "Send the question directly to map_boundary. After a join, verify the sites together and report the evidence.")) }
  where lead = admitLead . Just

advice :: Text -> Text -> W.Rules
advice key message = W.exactRule key W.Third $ \sample -> case W.signal sample of
  W.Inspecting -> Just (W.Advise message)
  _ -> Nothing

scoutSpec :: AgentSpec Scout Scouting
scoutSpec = defaultSpec
  { specTools = Scout (L.inspectionWith L.ByFile charge) (references charge) $ presentWith id $ syncTool
      ("Submit one of two replies. For a confirmed endpoint give path, line, representation (one bare identifier), assumedInvariant and uncheckedEdge. "
       <> "For a frontier give only unresolvedHop and, if known, path and line of the last verified site. Cite open browse lines. Optional ruledOutPaths lists other files you excluded.")
      file
  , afterTurn = Just (W.watchWith (W.openRequest <> advice "file_seam"
      "The lead collects the other sites. Open your endpoint in browse and submit file_seam now, or give unresolvedHop. Discovery budget 8, plus two citation reads.")) }
  where
    charge query = do
      scope <- currentRequest @B.Ticket @Text
      case scope of
        RequestUnavailable err -> pure (Left (T.pack (show err)))
        RequestActive _ ticket -> B.charge ticket query

file :: B.Finding -> Eff (ContextOrderedEffects Scouting) Text
file input = do
  scope <- currentRequest @B.Ticket @Text
  case scope of
    RequestUnavailable err -> pure (T.pack (show err))
    RequestActive _ ticket -> do
      result <- B.submit ticket input
      case result of
        Left why -> pure why
        Right () -> settle (pure scope) (const (Right "Filed"))

mapSeam :: Mapping f e => Model f -> Survey -> Eff e Report
mapSeam model job = do
  allowed <- admitLead Nothing
  case allowed of
    Left why -> pure (Report False False why)
    Right () -> do
      sender <- launch B.Producer (producerSeed job)
      receiver <- launch B.Consumer (consumerSeed job)
      case (sender, receiver) of
        (Right a, Right b) -> do
          handle <- R.start (B.ledger a b)
          let api = R.client handle
          issues <- wave api [a,b]
          first <- R.call (B.snapshot api) ()
          more <- case B.followUp first of
            Just (role, clue) | null issues && fromMaybe True (followFrontier job) -> do
              next <- launch role (Just clue)
              case next of
                Left err -> pure [T.pack (show err)]
                Right agent -> do
                  added <- R.call (B.extend api) agent
                  either (pure . (:[])) (const (wave api [agent])) added
            _ -> pure []
          book <- R.call (B.snapshot api) ()
          _ <- R.finish handle
          (pair, evidence) <- B.summarize book
          case pair of
            Just wire | null issues && null more -> do
              hits <- wireIndex wire
              pure (Report True True ("Joined. Verify with up to two browse batches.\n" <> evidence <> hits))
            _ -> pure (Report True False (T.unlines (["No verified join.",evidence] ++ issues ++ more)))
        issue -> pure (Report False False (T.pack (show issue)))
  where
    -- Dispatch all requests before waiting, including when one admission fails.
    wave api agents = do
      pending <- mapM (\a -> tryAs @RequestError $ request @Text a (B.ticket api) defaultRequestOptions) agents
      concat <$> mapM collect pending
    collect (Left problem) = pure [T.pack (show problem)]
    collect (Right pending) = do
      result <- await (settledResponse pending)
      pure $ case result of
        Right (Right _) -> []
        issue -> [T.pack (show issue)]
    launch role clue = tryAs @SpawnError $ spawnSubagent (FreshCtx (brief role clue)) SameDir
      ((defaultSpawnOptions model scoutSpec) {spawnLabel = Just (T.toLower (T.pack (show role)))})
    brief role clue = T.unlines
      [ "The lead handles this larger question: " <> question job
      , "Your only assignment: " <> case role of
          B.Producer -> "file the PRODUCING site. Cite the caller line that constructs and sends the outgoing handoff. Leave dispatch to the other scout."
          B.Consumer -> "file the CONSUMING site. Cite the receiver line that matches and dispatches the incoming handoff. Leave construction to the other scout."
      , maybe "" ("Starting clue: " <>) clue
      , "The lead automatically locates declarations and checks the wider contract. Stop at your endpoint. Aim for 3–5 rounds."
      , "Search for the action with search_text (optional globs array). Browse the hit and immediately file_seam. For Namespace::Action(x,y) the representation is Action."
      , "Only browse opens a citation. 8 discovery calls plus 2 final browse reads. File unresolvedHop if stuck. After Reply submitted finish in one sentence." ]

-- A conversation holds one survey. Count issued browse calls, even in a
-- single batch. Reflection supplies only the reference into durable history.
depth :: Int
depth = 32

admitLead :: Member Reflect e => Maybe L.Lookup -> Eff e (Either Text ())
admitLead (Just L.Recall) = pure (Right ())
admitLead action = do
  observed <- reflect depth
  case either (Left . T.pack . show) (surveyHistory decode) observed of
    Left why -> pure (Left why)
    Right calls -> do
      states <- mapM resolve calls
      pure (sequence states >>= authorize action)
  where
    resolve Launching = pure (Right Pending)
    resolve (Presented issued key output n)
      | Just ref <- decode output >>= reference issued key = do
          original <- inspectResult ref
          pure $ case original of
            Right value | Just report <- retained ref value ->
              Right (if launched report then Completed (joined report) n else Refused)
            _ -> Left "The ledger report could not be verified."
      | otherwise = pure (Left "Missing original map receipt.")

data SurveyState = Pending | Refused | Completed Bool Int deriving (Eq, Show)
data Attempt = Launching | Presented Text Text Text Int deriving (Eq, Show)

-- A rejected tool call does not spend the survey. Only a verified launch
-- consumes it. An ambiguous execution cannot authorize another wave.
authorize :: Maybe L.Lookup -> [SurveyState] -> Either Text ()
authorize action states = case [(ok,n) | Completed ok n <- states] of
  [] | length (filter (== Pending) states) > 1 -> Left "Call map_boundary by itself."
     | elem Pending states, Just _ <- action -> Left "Wait for the map receipt."
     | otherwise -> Right ()
  [(ok,n)] -> case action of
    Nothing -> Left "One survey per session. Use the filed evidence."
    Just query -> verify ok query n
  _ -> Left "Ambiguous launch history."

surveyHistory :: (Text -> Maybe Value) -> [ConversationTurn] -> Either Text [Attempt]
surveyHistory parse turns
  | length turns >= depth = Left "Survey history clipped. Start a fresh session."
  | otherwise = concat <$> mapM select [c | c <- calls, Budget.tool c == "map_boundary"]
  where
    calls = Budget.issued turns
    select c = case Budget.outputs c of
      [] -> Right [Launching]
      [output]
        | invalid (Budget.arguments c), Nothing <- (decode output >>= reference r k) -> Right []
        | otherwise -> Right [Presented r k output (Budget.attempts opens)]
      _ -> Left "Ambiguous map receipt."
      where
        (r,k) = Budget.operation c
        later = dropWhile ((/= (r,k)) . Budget.operation) calls
        opens = filter ((== "browse") . Budget.tool) later
    -- Harness rejects malformed inputs before invoking the Haskell handler.
    invalid raw = case parse raw of
      Just value@(Object fields)
        | Success _ <- (fromJSON value :: Result Survey) -> case jsonSchema (Proxy :: Proxy Survey) of
            Object schema | Just (Object properties) <- Map.lookup "properties" schema ->
              any (`Map.notMember` properties) (Map.keys fields)
            _ -> False
      _ -> True

reference :: Text -> Text -> Value -> Maybe ResultReference
reference issued key (Object item) = do
  value <- Map.lookup "resultRef" item
  Success ref <- pure (fromJSON value)
  if resultRequest ref == issued && resultCall ref == key then Just ref else Nothing
reference _ _ _ = Nothing

retained :: ResultReference -> Value -> Maybe Report
retained expected original = do
  (actual,Object item) <- Receipt.committed original
  Object presentation <- Map.lookup "presentation" item
  String "published" <- Map.lookup "status" presentation
  value <- Map.lookup "value" item
  Success report <- pure (fromJSON value)
  if actual == expected then Just report else Nothing

verify :: Bool -> L.Lookup -> Int -> Either Text ()
verify False _ _ = Right ()
verify True L.Recall _ = Right ()
verify True (L.OpenSource _) n | n <= 2 = Right ()
verify True _ _ = Left "After a join, use at most two browse batches and report the verified sites."

checks :: [(Text, Bool)]
checks =
  [ ("before map", history [batch] == Right [])
  , ("same batch counts", history [before,mapped,batch] == Right [Presented "m" "key" "x" 2])
  , ("clipped survey", isLeft (history (replicate depth batch)))
  , ("ambiguous output", isLeft (history [mapped,fragment [result]]))
  , ("split map receipt", history [launch,fragment [result],batch] == Right [Presented "m" "key" "x" 2])
  , ("completed calls count before next read", history [mapped,batch,settled] == Right [Presented "m" "key" "x" 3])
  , ("waiting for map", history [launch] == Right [Launching])
  , ("parallel map", isLeft (authorize Nothing [Pending,Pending]))
  , ("retry unlaunched", isRight (authorize Nothing [Refused,Refused,Pending]))
  , ("no repeated wave", isLeft (authorize Nothing [Completed False 1,Pending]))
  , ("reused call ids", history [other,mapped,batch] == Right [Presented "m" "key" "x" 2])
  , ("malformed and corrected", history [invalid,mapped,batch] == Right [Presented "m" "key" "x" 2])
  , ("corrected and joined", isRight (authorize (Just open) [Refused,Completed True 2]))
  , ("post-join attempts", isLeft (authorize (Just open) [Completed True 3]))
  , ("before join", verify False search 3 == Right ())
  , ("after join", isLeft (verify True search 0) && verify True open 2 == Right () && isLeft (verify True open 3))
  , ("free lead recall", verify True L.Recall 3 == Right ())
  , ("issued reference", reference "m" "key" visible == Just ref)
  , ("wrong call or request", reference "m" "other" visible == Nothing && reference "other" "key" visible == Nothing)
  , ("verified join", fmap joined (retained ref original) == Just True)
  , ("wrong incarnation", unverified (ref {resultIncarnation = "2"}) original)
  , ("presentation missing", unverified ref (receipt "failed"))
  , ("mutable projection cannot prove a join", unverified ref visible)
  , ("scouts have only ordered, read-only lenses and filing", case compileInstalledTools (specTools scoutSpec) of
       Left _ -> False
       Right surface -> let tools = declarations surface in
         sort (map dtdName tools) == ["browse","file_seam","find_files","git_diff","recall_page","search_text","xref"]
           && all ((== ContextOrdered) . dtdSchedule) tools) ]
  where
    history = surveyHistory (\raw -> Just (if raw == "invalid" then object ["queston" .= String "x"] else object ["question" .= String "trace"]))
    search = L.Discovery "x"
    open = L.OpenSource "x"
    call k name = TurnToolCall k name "{\"question\":\"trace the operation\"}"
    fragment body = (turn "fragment" body) {turnState = TurnUnknown}
    other = turn "earlier" [call "key" "browse",TurnToolResult "key" "old",call "1" "browse",TurnToolResult "1" "old"]
    invalid = turn "rejected" [TurnToolCall "key" "map_boundary" "invalid",TurnToolResult "key" "bad arguments"]
    turn r = ConversationTurn r (TurnCompleted Nothing) [] Nothing Nothing
    batch = turn "b" [call "1" "browse",call "2" "browse"]
    before = turn "start" [call "prior" "browse"]
    settled = fragment [TurnToolResult "1" "retired",TurnToolResult "2" ""]
    result = TurnToolResult "key" "x"
    launch = turn "m" [call "key" "map_boundary"]
    mapped = launch {turnItems = turnItems launch ++ [result]}
    ref = ResultReference "r" "/root" "1" "m" "key"
    visible = object ["resultRef" .= ref, "value" .= Report False False "mutable"]
    unverified expected envelope = case retained expected envelope of { Nothing -> True; _ -> False }
    original = receipt "published"
    receipt status = object ["nativeResult" .= object
      [ "version" .= (1 :: Int), "kind" .= String "workbench"
      , "operation" .= object
          [ "origin" .= object ["kind" .= String "embedded", "run" .= String "r"
                               , "actor" .= String "/root", "incarnation" .= String "1"]
          , "request_id" .= String "m", "call_id" .= String "key" ]
      , "body" .= object ["status" .= String "committed"
        , "publication" .= object ["status" .= String "published"]
        , "items" .= [object ["status" .= String "committed", "value" .= Report True True "evidence"
                             , "presentation" .= object ["status" .= String status]]]]]]
