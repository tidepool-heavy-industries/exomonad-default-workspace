{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Recover the canonical receipt behind a recent notebook result.
module Project.Notebook (LastCellError (..), lastCell) where

import Control.Monad.Freer (Eff, Member)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Project.Receipt as Receipt
import Tidepool.Aeson.FromJSON (Result (..), decode, fromJSON)
import Tidepool.Aeson.Value (Value (..))
import Tidepool.Effects.Core
  ( ConversationTurn (..), Reflect, ReflectError, ResultInspectionError,
    ResultReference (..), TurnItem (..), inspectResult, reflect )

data LastCellError
  = CellHistoryUnavailable ReflectError
  | CellResultUnavailable ResultInspectionError
  | CellResultUnverified
  deriving (Show)

-- | Search eight recent turns, including the active turn. A pending call or a
-- terminal with no retained receipt has no result reference to inspect.
lastCell :: Member Reflect e => Eff e (Either LastCellError (Maybe Value))
lastCell = do
  observed <- reflect 8
  case observed of
    Left problem -> pure (Left (CellHistoryUnavailable problem))
    Right turns ->
      case findReceipt turns of
        Nothing -> pure (Right Nothing)
        Just (request, call, ref)
          | resultRequest ref == request && resultCall ref == call -> do
              retained <- inspectResult ref
              pure $ case retained of
                Left problem -> Left (CellResultUnavailable problem)
                Right value
                  | any (issued ref) (receiptLocations value) -> Right (Just value)
                  | otherwise -> Left CellResultUnverified
          | otherwise -> pure (Left CellResultUnverified)
  where
    issued ref value = case Receipt.operation value of
      Just (actual, kind, _) -> actual == ref && (kind == "workbench" || kind == "failure")
      Nothing -> False

findReceipt :: [ConversationTurn] -> Maybe (Text, Text, ResultReference)
findReceipt turns = listToMaybe (concatMap candidates (reverse turns))
  where
    candidates turn =
      [ (turnIdentity turn, call, ref)
      | TurnToolResult call output <- reverse (turnItems turn)
      , [name] <- [[tool | TurnToolCall key tool _ <- turnItems turn, key == call]]
      , name == "haskell" || name == "haskell_sync"
      , Just receipt <- [decode output]
      , Just ref <- [findReference receipt]
      ]

findReference :: Value -> Maybe ResultReference
findReference = listToMaybe . mapMaybe reference . receiptLocations
  where
    reference value = case lookupField "resultRef" value of
      Just field | Success ref <- fromJSON field -> Just ref
      _ -> Nothing

receiptLocations :: Value -> [Value]
receiptLocations value = value : mapMaybe (\path -> at path value) paths
  where
    paths = [["result"], ["receipt"], ["receipt", "result"]]
    at [] entry = Just entry
    at (key:keys) entry = lookupField key entry >>= at keys

lookupField :: Text -> Value -> Maybe Value
lookupField key (Object fields) = Map.lookup key fields
lookupField _ _ = Nothing
