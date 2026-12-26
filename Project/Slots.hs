{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Shared context for presented, single-item results of type Either e (Page a).
-- A named slot holds a batch. A publication has no named slot and invalidates
-- observations of the affected resources across all slots in the same domain.
module Project.Slots
  ( Entry(..), Page(..), Retirement(..), single, batch, publish, present, pageBudget
  , Open, open, active, Recall(..), recall
  , advancePin, pinnedText
  , Candidate(..), decode, verified, observations, replacement, historical
  ) where

import Control.Monad (guard)
import Control.Monad.Freer (Eff, Member)
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy(..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import qualified Project.Receipt as Receipt
import Tidepool.Aeson.FromJSON (FromJSON(..), Result(..), fromJSON, withObject, (.:))
import Tidepool.Aeson.Schema (JsonSchema(..), objectSchema)
import Tidepool.Aeson.Value (Value(..), eitherDecodeValue, encodeValue, ToJSON(..))
import qualified Tidepool.Agent.Context as C
import Tidepool.Effects.Core
  (ContextReadWrite, ContextTransaction(..), Reflect, ResultReference(ResultReference), inspectResult)

-- Keep the domain's exact observation with the text it issued. A resource
-- identifies the underlying object, independently of its spelling or version.
data Entry a = Entry {resource :: Text, payload :: a, shown :: Text}
  deriving (Eq, Show, Generic)
instance ToJSON a => ToJSON (Entry a)
-- The generic decoder treats a concrete Maybe field as optional. A slot's
-- payload key is required even when its domain explicitly stores a Maybe.
instance FromJSON a => FromJSON (Entry a) where
  parseJSON = withObject "slot entry" $ \o -> Entry <$> o .: "resource" <*> o .: "payload" <*> o .: "shown"
instance JsonSchema a => JsonSchema (Entry a) where
  jsonSchema _ = objectSchema Nothing
    [("resource", jsonSchema (Proxy :: Proxy Text), True)
    ,("payload", jsonSchema (Proxy :: Proxy a), True)
    ,("shown", jsonSchema (Proxy :: Proxy Text), True)]

data Retirement = NoChange | Staged Text | Refused Text deriving (Eq, Show, Generic)
instance ToJSON Retirement
instance FromJSON Retirement
instance JsonSchema Retirement

data Page a = Page
  { slotDomain :: Text, slotName :: Maybe Text
  , entries :: [Entry a], retirement :: Retirement }
  deriving (Eq, Show, Generic)
instance ToJSON a => ToJSON (Page a)
instance FromJSON a => FromJSON (Page a)
instance JsonSchema a => JsonSchema (Page a)

-- One model-facing source budget per call, split among selections by browse.
pageBudget :: Int
pageBudget = 48 * 1024

single :: Member ContextReadWrite effects
       => Text -> Text -> Text -> a -> Text -> Eff effects (Page a)
single domain name key observation display =
  batch domain name (Entry key observation bounded :| [])
  where
    note = "\n… shortened, request a smaller selection.\n"
    bounded | T.length display <= pageBudget = display
            | otherwise = T.take (pageBudget - T.length note) display <> note

batch :: Member ContextReadWrite effects
      => Text -> Text -> NonEmpty (Entry a) -> Eff effects (Page a)
batch domain name (first :| rest) = do
  prior <- open domain
  stage prior (Page domain (Just name) (first : rest) NoChange)

publish :: Member ContextReadWrite effects => Open -> Entry a -> Eff effects (Page a)
publish previous@(Open domain _ _) observation =
  stage previous (Page domain Nothing [observation] NoChange)

present :: Page a -> Text
present page = case retirement page of
  NoChange -> body
  Staged _ -> line <> "Previous page retirement staged."
  Refused detail -> line <> "Previous pages retained. Recheck older observations. " <> detail
  where
    body = T.concat (map shown (entries page))
    line = if "\n" `T.isSuffixOf` body then body else body <> "\n"

-- Receipt publication and the presenter must both have succeeded. A Left
-- value may itself be published, but cannot establish a new observation.
receipt :: Value -> Maybe (ResultReference, Page Value)
receipt envelope = do
  (ref, Object item) <- Receipt.committed envelope
  Object display <- Map.lookup "presentation" item
  guard (Map.lookup "status" display == Just (String "published"))
  value <- Map.lookup "value" item
  case fromJSON value :: Result (Either Value (Page Value)) of
    Success (Right page)
      | not (null (entries page))
      , Map.lookup "output" item == Just (String (present page)) -> Just (ref, page)
    _ -> Nothing

data Recall = Recall
  { resultRun :: Text, resultActor :: Text, resultIncarnation :: Text
  , resultRequest :: Text, resultCall :: Text, entry :: Maybe Int }
  deriving (Generic)
instance FromJSON Recall
instance JsonSchema Recall

recall :: Member Reflect effects => Recall -> Eff effects (Either Text Text)
recall (Recall run actor incarnation request key index) = do
  let ref = ResultReference run actor incarnation request key
  observed <- inspectResult ref
  pure $ case observed of
    Left err -> Left (T.pack (show err))
    Right value -> historical ref index value

historical :: ResultReference -> Maybe Int -> Value -> Either Text Text
historical ref index value = do
  pages <- case receipt value of
    Just (actual, page) | actual == ref -> Right (entries page)
    _ -> Left "That result is not the requested successful page."
  selected <- case index of
    Nothing -> Right (T.concat (map shown pages))
    Just i | i > 0, e:_ <- drop (i - 1) pages -> Right (shown e)
    _ -> Left "Select a 1-based entry from this batch."
  pure ("Historical page (source may have changed)\n" <> selected)

-- Only the context owner can supply the canonical original and edit target.
-- Mutable text is checked for equality and never decoded for observations.
data Open = Open Text C.Context [(C.ContextTextTarget, ResultReference, Page Value)]

active :: FromJSON a => Open -> [Entry a]
active (Open _ _ pages) = observations pages

observations :: FromJSON a => [(t, ResultReference, Page Value)] -> [Entry a]
observations pages =
  [Entry key observation display | (_, _, page) <- pages
    , Entry key value display <- entries page, Success observation <- [fromJSON value]]

open :: Member ContextReadWrite effects => Text -> Eff effects Open
open domain = do
  context <- C.getContext
  originals <- mapM original (candidates False (C.textTargets context))
  pure (Open domain context (verified domain (concat originals)))
  where
    -- A fully retired page can explain a preceding partial projection.
    -- Otherwise avoid fetching its potentially large historical original.
    candidates _ [] = []
    candidates partial (target : rest)
      | C.targetSelector target /= C.ToolResultText = skip
      | Just marker <- T.stripPrefix markerPrefix body =
          let (_, suffix) = T.breakOn "\n" marker
          in if partial || T.length suffix > 1 then target : candidates True rest else skip
      | "\"slotDomain\"" `T.isInfixOf` body = target : skip
      | otherwise = skip
      where
        body = C.targetText target
        skip = candidates partial rest
    original target = do
      observed <- C.inspectOriginalText (C.targetReference target) C.ToolResultText
      pure $ case observed of
        C.OriginalTextAvailable raw ->
          [(target, observedPage) | Just observedPage <- [decode raw (C.targetText target)]]
        _ -> []

-- Decode only the owner-issued original. Equality with the active text is
-- checked before rendering any replacement, including a partial batch.
data Candidate = Original Value | Projected Value Text deriving (Eq, Show)

decode :: Text -> Text -> Maybe Candidate
decode raw current = do
  canonical <- either (const Nothing) Just (eitherDecodeValue raw)
  pure (if current == raw then Original canonical else Projected canonical current)

-- A newer read displaces the named slot and matching publication previews.
-- A mutation invalidates every alias of that resource but leaves peers visible.
data Later = Later (Set.Set Text) (Set.Set Text) (Set.Set Text)

empty :: Later
empty = Later Set.empty Set.empty Set.empty

remember :: Page a -> Later -> Later
remember page (Later names mutations observed) = case slotName page of
  Just name -> Later (Set.insert name names) mutations (Set.union keys observed)
  Nothing -> Later names (Set.union keys mutations) (Set.union keys observed)
  where keys = Set.fromList (map resource (entries page))

survivors :: Later -> Page a -> [Entry a]
survivors (Later names mutations observed) page = case slotName page of
  Just name | Set.member name names -> []
            | otherwise -> keep mutations
  Nothing -> keep observed
  where keep keys = filter (\e -> Set.notMember (resource e) keys) (entries page)

markerPrefix :: Text
markerPrefix = C.trimText "superseded page" "recall_page "

projection :: ResultReference -> [Entry a] -> Text
projection ref kept = markerPrefix <> encodeValue (toJSON ref) <> "\n" <> T.concat (map shown kept)

-- Derive the expected partial projection from immutable later results. Even
-- a subsequently retired mutation still explains a missing sibling. A valid
-- marker pasted over an unrelated target, or a fabricated subset, cannot
-- introduce a file reference. Targets are supplied in transcript order.
verified :: Text -> [(t, Candidate)] -> [(t, ResultReference, Page Value)]
verified domain = snd . foldr step (empty, [])
  where
    original (Original value) = value
    original (Projected value _) = value
    step (target, candidate) rest@(later, acc) =
      case receipt (original candidate) of
        Just (ref, page) | slotDomain page == domain ->
          let kept = survivors later page
              visible = case candidate of
                Original _ -> kept
                Projected _ current
                  | length kept < length (entries page), current == projection ref kept -> kept
                  | otherwise -> []
              newer = case retirement page of
                Staged _ -> remember page later
                _ -> later
          in (newer, if null visible then acc else (target, ref, page {entries = visible}) : acc)
        _ -> rest

replacement :: Page a -> ResultReference -> Page b -> Maybe Text
replacement incoming ref old = do
  guard (slotDomain incoming == slotDomain old)
  let kept = survivors (remember incoming empty) old
  guard (length kept < length (entries old))
  pure (projection ref kept)

stage :: Member ContextReadWrite effects => Open -> Page a -> Eff effects (Page a)
stage (Open _ context pages) incoming =
  case [C.replaceText target body | (target, ref, page) <- pages
         , Just body <- [replacement incoming ref page]] of
    [] -> pure incoming
    changes -> do
      let patch = C.contextPatch changes
      result <- case C.previewContext context patch of
        Left problems -> pure (refused problems)
        Right _ -> do
          staged <- C.stageContext patch
          pure $ case staged of
            C.ContextStaged (ContextTransaction key) -> Staged key
            C.ContextStageRefused problems -> refused problems
      pure incoming {retirement = result}
  where refused problems = Refused (T.take 280 (T.pack (show problems)))

-- | Move a retention key without changing any visible part of the old prefix.
-- Unpinned predecessors leave the window at the next plain-text compaction.
advancePin :: C.Context -> Text -> Text -> [C.ContextChange]
advancePin context key body =
  maybe [] (\unit -> [C.unpinUnit unit]) (C.lookupPin key context)
  ++ [C.appendPinnedNote key body []]

pinnedText :: C.Context -> Text -> Maybe Text
pinnedText context key = do
  unit <- C.lookupPin key context
  case [C.targetText target | target <- C.textTargets context,
        C.targetReference target == C.unitReference unit, C.targetSelector target == C.MessageText 0] of
    [body] -> Just body
    _ -> Nothing
