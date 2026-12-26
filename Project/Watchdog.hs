{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

-- | One afterTurn policy. Combine rules with (<>), keeping the most specific
-- rules first. A local detector supplies the action before any question runs.
module Project.Watchdog
  ( Rules, exactRule, fuzzyRule, watchWith, watchResults, Action (..), Sample (..), Signal (..)
  , Timing (..), Evidence (..), codingRules, stayWithin, maskedExit, emptyPoll, openRequest, paging, guessing, blocked
  , delegation, names, plan, Plan (..), Judgment (..), Skip (..), Decision (..)
  , question, decide, guidance, delivery
  ) where

import Control.Monad.Freer (Eff, Member)
import Data.List (nub, sortOn)
import Data.Maybe (isJust, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Jev.Operators as J
import qualified Jev.Recording as Recording
import qualified Project.TurnContext as TC
import Project.TurnContext (Round (..), Sample (..), Signal (..), Window (..), context, excerpt, safePath)
import Tidepool.Aeson.Value (Value, object, (.=))
import Tidepool.Actors.Exomonad (NotificationState (..), parentAgent, pollNotification, sendMessage)
import Tidepool.Agent.Contract (CompletedTurn (..), TurnDisposition (..), TurnNotification (..))
import Tidepool.Agent.Ref (agentAddressText, agentIdentity)
import Tidepool.Agent.Reply (requestIdNumber)
import Tidepool.Effects.Core
  ( ActorContext, Jev, Journal, Notifications, Reflect, ResultReference (..) )
import Tidepool.Journal (trace)

-- Escalation supplies a note for a real supervisor and separate advice for
-- the actor when running standalone.
data Action = Advise Text | Escalate Text Text deriving (Eq, Show)
type Detector = Sample -> Maybe Action

data Timing = First | Repeated | Third deriving (Eq, Show)
data Evidence = CommandPair | WithExplanation deriving (Eq, Show)
data Rule = Rule Text Timing Detector (Maybe (Evidence, Text)) | OpenRequest
newtype Rules = Rules [Rule]

instance Semigroup Rules where
  Rules xs <> Rules ys = Rules (xs <> ys)

instance Monoid Rules where
  mempty = Rules []

-- | The detector sees the newest observation. A refused send can retry once.
exactRule :: Text -> Timing -> Detector -> Rules
exactRule name timing detect = Rules [Rule name timing detect Nothing]

-- | Ask about successive observations with the same signal. Only the
-- detector's prepared action can run. Fuzzy rules need at least a pair.
fuzzyRule :: Text -> Timing -> Evidence -> Detector -> Text -> Rules
fuzzyRule name timing evidence detect recognition =
  Rules [Rule name timing detect (Just (evidence, recognition))]

names :: Rules -> [Text]
names (Rules rules) = map name rules
  where
    name OpenRequest = "open_request"
    name (Rule key _ _ _) = key

-- Labels enter both the Jev scope and the journal. Each configured name must
-- be unique, and a built-in name must retain its journal disposition and mode.
valid :: Rules -> Bool
valid rules@(Rules configured) = nub keys == keys && all wellFormed configured
  where
    keys = names rules
    wellFormed OpenRequest = True
    wellFormed (Rule name timing _ recognition)
      | Just (c, rest) <- T.uncons name, lower c, T.length rest <= 63
      , T.all (\x -> lower x || x == '_' || (x >= '0' && x <= '9')) rest
      , name /= "open_request" = case recognition of
          Nothing -> notElem name ["paging","guessing","blocked"]
          Just (_, patternText) -> timing /= First && not (T.null (T.strip patternText))
            && notElem name ["masked_exit","empty_poll","stay_within"]
      | otherwise = False
    lower x = x >= 'a' && x <= 'z'

codingRules :: Rules
codingRules = openRequest <> maskedExit <> emptyPoll <> paging <> guessing <> blocked

-- Opt in only on the specialist that can coordinate this assignment.
delegation :: Rules
delegation = exactRule "delegation" Repeated detect
  where
    detect sample | Inspecting <- signal sample =
      Just (Advise "Call coordinate with the base, disjoint assignments and integrated checks.")
    detect _ = Nothing

openRequest, maskedExit, emptyPoll, paging, guessing, blocked :: Rules
openRequest = Rules [OpenRequest]

maskedExit = exactRule "masked_exit" First detect
  where
    detect sample | Chained <- signal sample =
      Just (Advise "A semicolon can hide the first command's exit status. Check that step separately or chain dependent commands with &&.")
    detect _ = Nothing

emptyPoll = exactRule "empty_poll" Repeated detect
  where
    detect sample | Polling _ <- signal sample =
      Just (Advise "This job is still running without output. Give it a longer wait or continue independent work.")
    detect _ = Nothing

-- Only installed by the caller that actually assigned the path set.
stayWithin :: [Text] -> Rules
stayWithin owned = exactRule "stay_within" First detect
  where
    detect sample | Changed paths <- signal sample, path:_ <- filter (\p -> notElem p owned) paths =
      let hint = maybe "" (" at " <>) (safePath path)
          issue = "published a write outside the assigned paths" <> hint <> "."
      in Just (Escalate (issue <> " Check the assignment before integration.")
                        ("You " <> issue <> " Check the assignment with the operator before continuing."))
    detect _ = Nothing

paging = fuzzyRule "paging" Repeated CommandPair detect
  "Is the agent paging through successive stretches of source code?"
  where
    detect sample | Reading <- signal sample =
      Just (Advise ("For repeated reads" <> maybe "" (" of " <>) (readPath sample)
        <> ", use browse with firstLine to advance in the default slot, or name a second slot to compare."))
    detect _ = Nothing

guessing = fuzzyRule "guessing" Repeated CommandPair detect
  "Is the agent guessing variants of the same API or flag?"
  where
    detect sample | FailedIn _ <- signal sample =
      Just (Advise "Several variants have failed. Use browse to read the reported definition before retrying. For a workbench binding, use Tidepool.Introspection.info.")
    detect _ = Nothing

blocked = fuzzyRule "blocked" Third WithExplanation detect
  "Is the agent waiting for someone to settle a design choice?"
  where
    detect sample | FailedIn _ <- signal sample, not (T.null (explanation sample)) =
      Just (Escalate "may need a design decision. Ask which choice is blocking it and what it ruled out."
                     "State the unresolved choice and what you ruled out. Ask the operator for the decision.")
    detect _ = Nothing

data Skip = FinishingTurn | NoCandidate | MissingEvidence | FirstRound | Delivered | Pending
          | BudgetSpent | InvalidRules
  deriving (Eq, Show)
data Judgment = Exact | Ask Evidence Text [Sample] deriving (Eq, Show)
data Plan = Skip Skip | Act Text Action Judgment (Maybe Text) deriving (Eq, Show)
data Decision = Suggest | Abstain | Doubt deriving (Eq, Show)

reason :: Skip -> Text
reason FinishingTurn = "finishing"
reason NoCandidate = "no_candidate"
reason MissingEvidence = "missing_evidence"
reason FirstRound = "first_round"
reason Delivered = "delivered"
reason Pending = "pending"
reason BudgetSpent = "budget_spent"
reason InvalidRules = "invalid_rules"

eligible :: Rules -> Sample -> Bool
eligible (Rules rules) sample = or [isJust (detect sample) | Rule _ _ detect _ <- rules]

-- At most two consecutive opportunities per rule, even if Jev abstains.
-- Exact actions win. On failure three a voiced obstacle can take precedence
-- over retrying a guess. Otherwise keep the author's composition order.
choose :: Rules -> Int -> Sample -> Maybe (Text, Action, Maybe (Evidence, Text))
choose (Rules rules) count sample = listToMaybe
  [ (key, action, recognition)
  | Rule key timing detect recognition <- sortOn priority rules
  , case timing of
      First -> count <= 2
      Repeated -> count >= 2
      Third -> count == 3
  , Just action <- [detect sample] ]
  where
    priority (Rule _ timing _ recognition) = (isJust recognition, timing /= Third)
    priority _ = (False, False)

-- The optional key identifies the previous opportunity for this same rule.
-- Only the issuing actor's notification receipts can establish delivery.
plan :: Rules -> Window -> Plan
plan rules _ | not (valid rules) = Skip InvalidRules
plan rules (Window (Hit current : prior)) = collect [current] prior
  where
    collect [_,_,_,_] _ = Skip BudgetSpent
    collect _ (Unknown:_) = Skip MissingEvidence
    collect samples (Hit older:rest)
      | signal older == signal current, origin older == origin current = collect (older:samples) rest
    collect samples _ = case choose rules (length samples) current of
      Nothing | not (eligible rules current) -> Skip NoCandidate
              | length samples < 3 -> Skip FirstRound
              | otherwise -> Skip BudgetSpent
      Just (key, Escalate _ _, _) | elem key ["paging","guessing","masked_exit","empty_poll"] ->
        Skip InvalidRules
      Just (key, action, recognition) ->
        let pair = drop (length samples - 2) samples
            previous = case pair of
              [older,_] | Just (earlier, _, _) <- choose rules (length samples - 1) older
                        , earlier == key -> Just (resultRequest (source older))
              _ -> Nothing
        in Act key action (maybe Exact (\(mode, q) -> Ask mode q pair) recognition) previous
    origin sample = let ref = source sample in (resultRun ref, resultActor ref, resultIncarnation ref)
plan _ (Window (Unknown:_)) = Skip MissingEvidence
plan _ _ = Skip NoCandidate

-- Accepted notifications may still be queued. Refusals create no receipt.
-- Only a single confirmed presentation establishes the delivery latch.
delivery :: [Either e NotificationState] -> Maybe Skip
delivery [] = Nothing
delivery [Right NotificationPresented] = Just Delivered
delivery [Right NotificationAccepted] = Just Pending
delivery _ = Just MissingEvidence

guidance :: Action -> Text -> a -> Maybe a -> (Text, a, Text)
guidance (Escalate note _) child _ (Just supervisor) =
  ("parent", supervisor, "Child " <> child <> " " <> note)
guidance action _ self _ = ("self", self, "<system-reminder>\n" <> text <> "\n</system-reminder>")
  where text = case action of
          Advise advice -> advice
          Escalate _ advice -> advice

question :: Text -> Evidence -> Text -> [(Text, Value)] -> [Sample] -> J.Query J.Yes
question key mode recognition fields samples = J.scope key $
  J.question (J.rawState input) #event (J.noul recognition)
  where
    input = object (("attempts" .= map evidence samples) : fields)
    evidence sample = object $
      [ "request" .= resultRequest (source sample)
      , "call" .= (if T.length call <= 160 then Just call else Nothing)
      , "command" .= excerpt 320 (script sample)
      , "output" .= excerpt 800 (diagnostic sample)
      ] ++ ["explanation" .= excerpt 400 (explanation sample) | mode == WithExplanation]
      where call = resultCall (source sample)

decide :: J.Yes -> Decision
decide answer = case J.judge J.careful answer of
  Left _ -> Doubt
  Right settled -> if J.settledValue settled then Suggest else Abstain

watchWith :: (Member Notifications effects, Member ActorContext effects,
              Member Jev effects, Member Journal effects, Member Reflect effects)
          => Rules -> CompletedTurn -> Eff effects ()
watchWith = watchResults []

-- Each detector sees the semantic value from a committed tool result.
-- The usual exact/fuzzy policy owns admission, delivery and episode state.
watchResults :: (Member Notifications effects, Member ActorContext effects,
                 Member Jev effects, Member Journal effects, Member Reflect effects)
             => [TC.Detector] -> Rules -> CompletedTurn -> Eff effects ()
watchResults detectors rules@(Rules configured) turn = do
  next <- case turnDisposition turn of
    _ | not (valid rules) -> pure (Skip InvalidRules)
      | null configured -> pure (Skip NoCandidate)
    Finishing | Just request <- turnOpenRequest turn, any finishing configured ->
      pure (Act "open_request" (Advise ("Request " <> T.pack (show (requestIdNumber request))
            <> " is still open. Send a typed reply or report the blocker before finishing.")) Exact Nothing)
    Finishing -> pure (Skip FinishingTurn)
    Continuing -> plan rules <$> context detectors (eligible rules) turn
  case next of
    Skip why -> skip why
    Act hook action judgment previous -> do
      supervisor <- case action of
        Advise _ -> pure Nothing
        Escalate _ _ -> parentAgent
      let (target, recipient, body) = guidance action (agentAddressText self) self supervisor
          matches origin request = case turnOpenRequest turn of
            Just current -> request == Just current
            Nothing -> request == Nothing && Just origin == previous
          receipts = [receipt | (origin, request, agent, receipt) <- turnNotifications turn
                              , matches origin request, agentIdentity agent == agentIdentity recipient]
          observe (TurnAdmitted receipt) = pollNotification receipt
          observe TurnAdmissionUnconfirmed = pure (Right NotificationUnconfirmed)
      status <- delivery <$> mapM observe receipts
      case status of
        Just why -> skip why
        Nothing -> do
          send <- decideTurn hook judgment
          if send then do
            sent <- sendMessage recipient body
            record "turn-guidance"
              [ "hook" .= hook, "target" .= target, "admitted" .= either (const False) (const True) sent ]
          else pure ()
  where
    finishing OpenRequest = True
    finishing _ = False
    self = turnAgent turn
    key = completedTurnId turn
    (actor, incarnation) = agentIdentity self
    disposition = case turnDisposition turn of
      Continuing -> "continuing" :: Text
      Finishing -> "finishing"
    owner = ["actor" .= actor, "incarnation" .= incarnation, "disposition" .= disposition]
    record stage fields = trace stage key (object (("version" .= (3 :: Int)) : owner ++ fields))
    skip why = record "turn-events" ["decision" .= ("skipped" :: Text), "reason" .= reason why]
    decideTurn hook Exact = do
      record "turn-events" ["decision" .= ("exact" :: Text), "labels" .= [hook]]
      pure True
    decideTurn hook (Ask mode recognition samples) = do
      observed <- J.runQuery (question hook mode recognition (("request" .= key) : owner) samples)
      let result = decide <$> J.result observed
          decision = case result of
            Left _ -> "failed" :: Text
            Right Suggest -> "suggest"
            Right Abstain -> "abstain"
            Right Doubt -> "doubt"
          failure = either (Just . T.take 512 . T.pack . show) (const Nothing) result
          archive = Recording.recordingArchive (J.recordings observed)
      record "turn-events"
        [ "decision" .= decision, "labels" .= [hook], "failure" .= failure
        , "archive" .= Recording.archiveValue archive ]
      pure (case result of Right Suggest -> True; _ -> False)
