{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Admit locally before reflecting. Historical presentations omit semantic
-- command facts, so follow their issued references back to the original items.
module Project.TurnContext
  ( Detector, Signal (..), Sample (..), Round (..), Window (..)
  , Source (..), observe, observeFrom, window, history, context, excerpt, readTarget, safePath
  ) where

import Control.Monad (guard)
import Control.Monad.Freer (Eff, Member)
import Data.Char (isAlphaNum, isDigit)
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Project.Browse as Browse
import qualified Project.Receipt as Receipt
import qualified Project.Shell as Shell
import qualified Project.Slots as Slots
import Tidepool.Aeson.FromJSON (Result (..), decode, fromJSON)
import Tidepool.Aeson.Value (Value (..), eitherDecodeValue, object, (.=))
import Tidepool.Agent.Contract (CompletedTurn (..))
import qualified Tidepool.Command.Tools as Command
import qualified Tidepool.File as File
import Tidepool.Effects.Core
  ( ConversationRole (..), ConversationTurn (..), ConversationTurnState (..)
  , Reflect, ResultReference (..), TurnItem (..), inspectResult, reflect )

-- Only enrolled tools contribute typed findings. Match the retained semantic
-- result, even if the visible presentation was replaced by a later page.
type Detector = (Text, Value -> Maybe Text)

data Signal = Authored Text | Inspecting | Reading | FailedIn (Maybe Text) | Polling Text | Chained | Changed [Text]
  deriving (Eq, Show)
data Sample = Sample
  { source :: ResultReference, signal :: Signal
  , script :: Text, diagnostic :: Text, explanation :: Text, readPath :: Maybe Text
  } deriving (Eq, Show)
data Round = Break | Unknown | Hit Sample deriving (Eq, Show)

-- Newest first, including the current response. Unknown is never a reset.
newtype Window = Window [Round] deriving (Eq, Show)

excerpt :: Int -> Text -> Value
excerpt limit body = object ["text" .= portion, "truncated" .= clipped]
  where
    clipped = not (T.null (T.drop limit body))
    half = limit `div` 2
    portion | clipped = T.take half body <> "\n…\n" <> T.takeEnd half body
            | otherwise = body

-- Name only a literal operand in the actor's own directory. Compound Bash,
-- substitutions and globs still get useful advice without a fabricated path.
readTarget :: Maybe Text -> Text -> Maybe Text
readTarget Nothing cmd
  | not (T.any (\c -> c == '\n' || c == '\r') cmd) = case T.words cmd of
      ["cat", file] -> safePath file
      ["cat", "--", file] -> safePath file
      [tool, "-n", count, file]
        | tool == "head" || tool == "tail", T.all isDigit count -> safePath file
      ["sed", "-n", range, file] | simpleRange range -> safePath file
      ["sed", "-n", range, "--", file] | simpleRange range -> safePath file
      _ -> Nothing
  where
    simpleRange = T.all (\c -> isDigit c || c `elem` (",p'" :: String))
readTarget _ _ = Nothing

safePath :: Text -> Maybe Text
safePath file
  | not (T.null file)
  , not ("-" `T.isPrefixOf` file)
  , not ("/" `T.isPrefixOf` file)
  , ".." `notElem` T.splitOn "/" file
  , T.length file <= 256
  , T.all (\c -> isAlphaNum c || c `elem` ("._/-" :: String)) file = Just file
  | otherwise = Nothing

-- Use the full call id only within its issuing request. A command which
-- merely prints something looking like a receipt cannot supply these facts.
command :: ResultReference -> Text -> Text -> Value -> Maybe Round
command actual args prose (Object item) = do
  Command.Execute { Command.cmd = cmd, Command.workdir = dir, Command.intent = intent } <- decode args
  String output <- Map.lookup "output" item
  value <- Map.lookup "value" item
  Success facts <- pure (fromJSON value)
  let sample kind = Hit (Sample actual kind cmd output
                         (T.strip (T.intercalate "\n" (prose : maybe [] pure intent))) (readTarget dir cmd))
  pure $ case facts of
    Command.ObservedCommand
      { Command.state = Command.Finished, Command.successful = Just ok
      , Command.outcome = Just (Command.OutcomeExited code)
      , Command.cleanup = Just Command.CleanupClean
      , Command.complete = True, Command.payload_lines = size }
      | ok && code == 0 && simpleChain cmd -> sample Chained
      | ok && code == 0 && size >= 0 -> if size > Shell.rawLineThreshold then sample Reading else Break
      | not ok && code /= 0 -> sample (FailedIn dir)
    _ -> Unknown
command _ _ _ _ = Nothing

-- Recognize only two literal simple commands. Shell quoting, control flow,
-- assignments, expansion, redirects and pipelines require a real shell parser.
simpleChain :: Text -> Bool
simpleChain cmd = case T.splitOn ";" cmd of
  [a,b] -> simple a && simple b
  _ -> False
  where
    simple part = T.all literal part && case T.words part of
      name:_ -> name `notElem` ["if","then","fi","for","case","while","do","done","until",
                              "else","elif","esac","in","function","time","exec","exit","return","set"]
      _ -> False
    literal c = isAlphaNum c || c `elem` (" \t_./:+-@" :: String)

-- Seeing zero displayed lines is not sufficient when the output is missing
-- or clipped. Both observed stream ends must actually be zero.
poll :: ResultReference -> Text -> Value -> Maybe Round
poll ref args (Object item) = do
  Command.WriteInput {Command.session_id = key, Command.chars = input, Command.close_stdin = close} <- decode args
  value <- Map.lookup "value" item
  Success facts <- pure (fromJSON value)
  case facts of
    Command.ObservedCommand {Command.session_id = job, Command.state = status,
        Command.payload_lines = 0, Command.stdout_end = Just 0, Command.stderr_end = Just 0,
        Command.outcome = Nothing, Command.successful = Nothing, Command.cleanup = Nothing}
      | job == key, not (T.null job), maybe True T.null input, close /= Just True
      , status `elem` [Command.Queued, Command.Starting, Command.Running] ->
          Just (Hit (Sample ref (Polling job) "" "" "" Nothing))
    _ -> Just Break
poll _ _ _ = Nothing

-- The coding tools' typed receipt binds the authored path to a successful
-- publication. Never infer write scope from shell text, reads or conflicts.
change :: ResultReference -> Text -> Value -> Maybe Round
change ref args (Object item) = do
  Right (Object input) <- pure (eitherDecodeValue args)
  String requested <- Map.lookup "path" input
  value <- Map.lookup "value" item
  case fromJSON value :: Result (Either Value Browse.Page) of
    Success (Right (Slots.Page domain Nothing [Slots.Entry resolved (Browse.Written file target _) _] _))
      | domain == Browse.fileDomain, file == requested, resolved == File.referencePath target ->
          Just (Hit (Sample ref (Changed [file]) "" "" "" Nothing))
    Success (Left _) -> Just Break
    _ -> Nothing
change _ _ _ = Nothing

-- Only the live hook receives authoritative native envelopes. Reflected tool
-- text is editable, including text that looks exactly like such an envelope.
data Source m = Current | Historical (ResultReference -> m (Maybe Value))

-- A round that also edits, coordinates or calls any other tool is not exploration.
inspectionOnly :: [TurnItem] -> Bool
inspectionOnly items = not (null tools) && all inspecting tools
  where
    tools = [name | TurnToolCall _ name _ <- items]
    inspecting name = elem name ["commit_hunk","line_history","blame","git_log","xref","find_files","search_text","git_diff","browse","recall_page"]

-- A context replacement can leave the results of one inspection batch
-- on adjacent snapshots. Join only a complete bijection. observeFrom
-- still verifies each original against the issuing request and actor.
inspectionBatch :: [ConversationTurn] -> Maybe (ConversationTurn, [ConversationTurn])
inspectionBatch recent = do
  let (pieces, earlier) = span resultOnly recent
  guard (not (null pieces))
  issuing : rest <- pure earlier
  TurnCompleted _ <- pure (turnState issuing)
  let items = turnItems issuing ++ concatMap turnItems (reverse pieces)
      calls = [key | TurnToolCall key _ _ <- items]
      results = [key | TurnToolResult key _ <- items]
  guard (inspectionOnly items && nub calls == calls && sort calls == sort results)
  pure (issuing {turnItems = items}, rest)
  where
    resultOnly t = case turnState t of
      TurnUnknown -> not (null (turnItems t)) && all result (turnItems t)
      _ -> False
    result TurnToolResult {} = True
    result _ = False

-- Count rounds, not parallel calls. Mixed outcomes cannot establish a
-- single episode. Using a slot ends a survey but cannot clear a failed job.
observe :: Monad m => Source m -> Text -> [TurnItem] -> m Round
observe = observeFrom [] Nothing

observeFrom :: Monad m => [Detector] -> Maybe Sample -> Source m -> Text -> [TurnItem] -> m Round
observeFrom detectors current mode key items = select <$> mapM readCall calls
  where
    usedSlot = or [name == "browse" || name == "recall_page" | TurnToolCall _ name _ <- items]
    focused = or [True | TurnToolCall _ "bash" args <- items
                       , Just Command.Execute {Command.focus = Just _} <- [decode args]]
    calls = [(k, args, parse) | TurnToolCall k name args <- items, Just parse <- [parser name]]
    parser name | Just classify <- lookup name detectors = Just $ \ref _ item -> do
      Object fields <- pure item
      result <- Map.lookup "value" fields
      pure $ case classify result of
        Nothing -> Break
        Just tag -> Hit (Sample ref (Authored tag) name "" "" Nothing)
    parser "bash" = Just (\ref args -> command ref args prose)
    parser "write_stdin" = Just poll
    parser "edit" = Just change
    parser "write" = Just change
    parser _ | exploring = Just (\ref _ _ -> Just (Hit (Sample ref Inspecting "" "" "" Nothing)))
    parser _ = Nothing
    authored = case signal <$> current of { Just (Authored _) -> True; _ -> False }
    exploring = inspectionOnly items && maybe True ((== Inspecting) . signal) current
    prose = T.intercalate "\n" [s | TurnMessage RoleAssistant s <- items]
    readCall (k, args, parse) = case ([() | TurnToolCall c _ _ <- items, k == c],
                               [out | TurnToolResult c out <- items, k == c]) of
      ([_], [out]) -> do
        let matches ref = resultRequest ref == key && resultCall ref == k
            retained fetch ref = do
              stored <- fetch ref
              pure $ do
                (actual, item) <- stored >>= Receipt.committed
                guard (actual == ref)
                pure (actual, item)
        original <- case mode of
          Current -> pure (decode out >>= Receipt.committed)
          Historical fetch
            -- Slot replacement can remove the projected resultRef. Look up the
            -- reflected call on this actor and require the exact issued receipt.
            | exploring || authored, Just sample <- current ->
                retained fetch ((source sample) { resultRequest = key, resultCall = k })
            | Just (Object envelope) <- decode out
            , Just v <- Map.lookup "resultRef" envelope
            , Success ref <- fromJSON v, matches ref -> retained fetch ref
            | otherwise -> pure Nothing
        pure $ case original of
          Just (ref, item) | matches ref, Just r <- parse ref args item -> r
          _ -> Unknown
      _ -> pure Unknown
    select rounds
      | first:_ <- [s | Hit s <- rounds, Changed _ <- [signal s]] =
          let paths = sort (nub [p | Hit s <- rounds, Changed ps <- [signal s], p <- ps])
          in Hit (first { signal = Changed paths })
      | s:_ <- [a | Hit a <- rounds, signal a == Chained] = Hit s
      | Unknown `elem` rounds = Unknown
      | focused = Break
      | s:ss <- [a | Hit a <- rounds, not (usedSlot && signal a == Reading)] =
          if all ((== signal s) . signal) ss
            then Hit (if all ((== readPath s) . readPath) ss then s else s { readPath = Nothing })
            else Unknown
      | otherwise = Break

-- Mailbox entries may share a response or occupy a separate position. Four
-- actual model rounds suffice to distinguish the two opportunities from a
-- spent budget. A clipped window cannot establish the start of a streak.
depth :: Int
depth = 12

window :: forall m. Monad m => (ResultReference -> m (Maybe Value)) -> Sample
       -> [ConversationTurn] -> m Window
window = history []

history :: forall m. Monad m => [Detector] -> (ResultReference -> m (Maybe Value)) -> Sample
        -> [ConversationTurn] -> m Window
history detectors fetch current turns = case break ((== resultRequest (source current)) . turnIdentity) turns of
  (_, []) -> pure (Window [Unknown])
  (past, _:_) -> do
    earlier <- readPrior 3 (reverse past)
    pure (Window (Hit current : earlier))
  where
    mailbox t = not (null (turnItems t)) && all isInput (turnItems t)
    isInput (TurnMessage RoleUser _) = True
    isInput _ = False
    readPrior :: Int -> [ConversationTurn] -> m [Round]
    readPrior 0 _ = pure []
    readPrior _ [] = pure [Unknown | length turns >= depth]
    readPrior n (t:ts) | mailbox t = readPrior n ts
    readPrior n recent@(t:_)
      | signal current == Inspecting, TurnUnknown <- turnState t = case inspectionBatch recent of
          Just (issuing, earlier) -> readPrior n (issuing : earlier)
          Nothing -> pure [Unknown]
    readPrior n (t:ts) = case turnState t of
      TurnCompleted _ -> do
        prior <- observeFrom detectors (Just current) (Historical fetch) (turnIdentity t) (turnItems t)
        case prior of
          Hit s | signal s == signal current -> (prior :) <$> readPrior (n-1) ts
          _ -> pure [prior]
      _ -> pure [Unknown]

context :: Member Reflect effects => [Detector] -> (Sample -> Bool) -> CompletedTurn -> Eff effects Window
context detectors eligible turn = do
  current <- observeFrom detectors Nothing Current (completedTurnId turn) (completedItems turn)
  case current of
    Hit sample | eligible sample -> do
      past <- reflect depth
      case past of
        Left _ -> pure (Window [Unknown])
        Right turns -> history detectors (fmap (either (const Nothing) Just) . inspectResult) sample turns
    Hit _ -> pure (Window [Break])
    _ -> pure (Window [current])
