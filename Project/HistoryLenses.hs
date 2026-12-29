{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

-- | Follow a search into a selected patch or a line's origin. All four
-- tools reuse git_history unless the caller names a comparison slot.
module Project.HistoryLenses
  ( History(..), history, Log(..), Hunk(..), Range(..), Origin(..)
  , gitLog, commitHunk, lineHistory, blameLine
  ) where

import Tidepool.Abort (Abort)
import Control.Monad.Freer (Eff, Member)
import Data.Text (Text)
import GHC.Generics (Generic)
import qualified Project.Lenses as L
import qualified Project.Slots as Slots
import Tidepool.Aeson.FromJSON (FromJSON)
import Tidepool.Agent.Contract (AsServerT, type (:-), Sync, Call, JsonSchema, presentWith, syncTool)
import Tidepool.Agent.Watch (Watches)
import Tidepool.Effects.Core (Commands)

data Log = Log
  { pickaxe :: Maybe Text, grep :: Maybe Text, paths :: Maybe [Text], slot :: Maybe Text }
  deriving (Generic)
instance FromJSON Log
instance JsonSchema Log

data Hunk = Hunk {oid :: Text, paths :: [Text], slot :: Maybe Text} deriving (Generic)
instance FromJSON Hunk
instance JsonSchema Hunk

data Range = Range
  { path :: Text, firstLine :: Int, lastLine :: Int, slot :: Maybe Text } deriving (Generic)
instance FromJSON Range
instance JsonSchema Range

data Origin = Origin {path :: Text, line :: Int, slot :: Maybe Text} deriving (Generic)
instance FromJSON Origin
instance JsonSchema Origin

type Page = Either Text (Slots.Page [Text])

data History mode = History
  { git_log :: mode :- Sync (Call Log Page)
  , commit_hunk :: mode :- Sync (Call Hunk Page)
  , line_history :: mode :- Sync (Call Range Page)
  , blame :: mode :- Sync (Call Origin Page)
  } deriving (Generic)

history :: (Member Commands effects, Member Abort effects, Member Watches effects) => History (AsServerT (Eff effects))
history = History
  { git_log = presentWith (either id Slots.present) $ syncTool
      "Recent 20 commits from HEAD, optionally restricted to paths. Add pickaxe for a changed literal or grep for literal message text. Summaries replace git_history unless you name another slot."
      (L.inspect . gitLog)
  , commit_hunk = presentWith (either id Slots.present) $ syncTool
      "Patch at a full 40-hex oid for one or more literal paths. Merges compare the first parent. Shared slot git_history."
      (L.inspect . commitHunk)
  , line_history = presentWith (either id Slots.present) $ syncTool
      "Trace firstLine through lastLine in path at HEAD. Up to 40 lines and five changes. Shared slot git_history."
      (L.inspect . lineHistory)
  , blame = presentWith (either id Slots.present) $ syncTool
      "Find the commit for one 1-based line of path at HEAD. Choose another slot to compare with git_history."
      (L.inspect . blameLine)
  }

gitLog :: Log -> Either Text L.Recipe
gitLog (Log Nothing Nothing files name) = L.historyRecipe (L.Recent files) name
gitLog (Log (Just term) Nothing files name) = L.historyRecipe (L.LogCount term files) name
gitLog (Log Nothing (Just term) files name) = L.historyRecipe (L.LogMessage term files) name
gitLog _ = Left "Use at most one of pickaxe or grep."

commitHunk :: Hunk -> Either Text L.Recipe
commitHunk (Hunk commit files name) = L.historyRecipe (L.CommitHunk commit files) name

lineHistory :: Range -> Either Text L.Recipe
lineHistory (Range file first end name) = L.historyRecipe (L.LineHistory file first end) name

blameLine :: Origin -> Either Text L.Recipe
blameLine (Origin file n name) = L.historyRecipe (L.BlameLine file n) name
