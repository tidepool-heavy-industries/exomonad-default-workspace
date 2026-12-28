{-# LANGUAGE OverloadedStrings #-}

-- | Both source pages and shell observations are single-item workbench calls.
module Project.Receipt (committed, operation) where

import Control.Monad (guard)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Tidepool.Aeson.Value (Value (..), toJSON)
import Tidepool.Effects.Core (ResultReference (..))

committed :: Value -> Maybe (ResultReference, Value)
committed value = do
  (ref, kind, body) <- operation value
  guard (kind == "workbench")
  guard (Map.lookup "status" body == Just (String "committed"))
  Object publication <- Map.lookup "publication" body
  guard (Map.lookup "status" publication == Just (String "published"))
  Array [Object item] <- Map.lookup "items" body
  guard (Map.lookup "status" item == Just (String "committed"))
  pure (ref, Object item)

-- The inspectResult envelope identifies the operation that issued its body.
operation :: Value -> Maybe (ResultReference, Text, Map.Map Text Value)
operation (Object envelope) = do
  Object native <- Map.lookup "nativeResult" envelope
  guard (Map.lookup "version" native == Just (toJSON (1 :: Int)))
  String kind <- Map.lookup "kind" native
  Object op <- Map.lookup "operation" native
  Object origin <- Map.lookup "origin" op
  guard (Map.lookup "kind" origin == Just (String "embedded"))
  String run <- Map.lookup "run" origin
  String actor <- Map.lookup "actor" origin
  String incarnation <- Map.lookup "incarnation" origin
  String request <- Map.lookup "request_id" op
  String key <- Map.lookup "call_id" op
  Object body <- Map.lookup "body" native
  pure (ResultReference run actor incarnation request key, kind, body)
operation _ = Nothing
