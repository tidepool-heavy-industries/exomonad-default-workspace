{-# LANGUAGE OverloadedStrings #-}

-- | A provider may reuse a call ID in a later request. Match results within
-- the issuing turn, including consecutive result fragments left by folding.
module Project.InspectionBudget (Issued (..), issued, attempts) where

import Data.Text (Text)
import Tidepool.Effects.Core
  ( ConversationTurn (..), ConversationTurnState (..), TurnItem (..) )

data Issued = Issued
  { operation :: (Text, Text), tool :: Text, arguments :: Text, outputs :: [Text] }

issued :: [ConversationTurn] -> [Issued]
issued [] = []
issued (turn:rest) =
  [Issued (turnIdentity turn,key) name args [out | TurnToolResult k out <- items, k == key]
   | TurnToolCall key name args <- turnItems turn] ++ issued later
  where
    (pieces,later) = span fragment rest
    items = turnItems turn ++ concatMap turnItems pieces
    fragment t = case turnState t of
      TurnUnknown -> not (null (turnItems t)) && all result (turnItems t)
      _ -> False
    result TurnToolResult {} = True
    result _ = False

-- Count all calls in the current batch even when they have not yet settled.
-- If the current invocation is absent, reserve one past the completed calls.
attempts :: [Issued] -> Int
attempts calls = max (length calls) (1 + length (filter (not . null . outputs) calls))
