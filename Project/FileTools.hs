{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

-- | File observations and edits share a context-ordered lane. The same recall
-- handler can retrieve historical pages from any Project.Slots domain.
module Project.FileTools (FileTools, tools) where

import Tidepool.Abort (Abort)
import Control.Monad.Freer (Eff, Member)
import Data.Text (Text)
import GHC.Generics (Generic)
import qualified Project.Browse as Browse
import qualified Project.Edit as Edit
import qualified Project.Slots as Slots
import Tidepool.Agent.Contract
  ( AsServerT, Call, Sync, type (:-), presentWith, raiseContextOrdered, syncTool )
import Tidepool.Effects.Authored (FsRead, FsWrite)
import Tidepool.Effects.Core (Reflect)

data FileTools mode = FileTools
  { browse :: mode :- Sync (Call Browse.Request (Either Text Browse.Page))
  , recall_page :: mode :- Sync (Call Slots.Recall (Either Text Text))
  , edit :: mode :- Sync (Call Edit.Input (Either Edit.Failure Edit.Receipt))
  , write :: mode :- Sync (Call Edit.Write (Either Edit.Failure Edit.Receipt))
  }
  deriving (Generic)

tools :: (Member FsRead effects, Member Abort effects, Member FsWrite effects, Member Reflect effects)
  => FileTools (AsServerT (Eff effects))
tools = FileTools
  { browse = presentWith (either id Slots.present) $ syncTool
      "Read path before editing. Defaults to 240 numbered lines from firstLine 1. Batch more ranges in also [{path, firstLine?, lastLine?}]. Reuse slot (default source) to retire old pages or choose another to compare."
      Browse.readPage
  , recall_page = presentWith (either id id) $ syncTool
      "Recall a historical batch by its marker reference. Optional entry is 1-based."
      (raiseContextOrdered . Slots.recall)
  , edit = presentWith Edit.render $ syncTool
      "Apply edits [{old, new}] to a browsed path. Each old must match exactly once. The committed preview is ready for follow-up edits."
      Edit.editFile
  , write = presentWith Edit.render $ syncTool
      "Write contents with mode create for a new path or replace for a browsed file. Edit the committed version directly from its preview."
      Edit.writeFile
  }
