{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

module Project.Tools (WorkspaceTools, CodingTools, Toolset (..), tools, withFileTools) where

import Control.Monad.Freer (Eff, Member)
import Data.Text (Text)
import GHC.Generics (Generic)
import Tidepool.Agent.Watch (Watches)
import Tidepool.Agent.Contract
  ( AgentSpec (..), AsServerT, HaskellTools, HaskellCell, haskellSync, haskellTools
  , KnownToolEffects, ConcurrentEffects, type (:-), Sync, Call
  , ReloadInput, ReloadError, ReloadOutcome, standardReload, presentWith, syncTool, raiseContextOrdered )
import Tidepool.Effects.Authored (FsRead, FsWrite)
import Tidepool.Effects.Core (BoundWorktree, Commands, Console, Jev, Reflect)
import Tidepool.Agent.Reply (Replies)
import qualified Tidepool.Command.Tools as Command
import qualified Project.Browse as Browse
import qualified Project.Edit as Edit
import qualified Project.Shell as Shell
import qualified Project.Slots as Slots
import qualified Project.ReviewTools as ReviewTools

data Toolset notebook mode = Toolset
  { notebook :: notebook mode
  , shell :: Command.ShellTools mode
  , review :: ReviewTools.ReviewTools mode
  , reload :: mode :- Sync (Call ReloadInput (Either ReloadError ReloadOutcome))
  }
  deriving (Generic)

type WorkspaceTools effects = Toolset (HaskellTools effects)
type CodingTools effects = Toolset (CodingNotebook effects)

tools ::
  ( KnownToolEffects effects, ConcurrentEffects effects
  , Member Commands effects, Member Watches effects, Member Console effects, Member Jev effects, Member Reflect effects
  , Member Replies effects, Member BoundWorktree effects
  ) =>
  WorkspaceTools effects (AsServerT (Eff effects))
tools = Toolset {notebook = haskellTools, shell = Shell.tools, review = ReviewTools.tools, reload = standardReload}

-- The coding notebook and file tools share one context-ordered lane. Retain
-- the installed shell, review, reload and lifecycle hooks for this actor.
data CodingNotebook effects mode = CodingNotebook
  { haskell :: mode :- Sync (HaskellCell effects)
  , browse :: mode :- Sync (Call Browse.Request (Either Text Browse.Page))
  , recall_page :: mode :- Sync (Call Slots.Recall (Either Text Text))
  , edit :: mode :- Sync (Call Edit.Input (Either Edit.Failure Edit.Receipt))
  , write :: mode :- Sync (Call Edit.Write (Either Edit.Failure Edit.Receipt))
  }
  deriving (Generic)

withFileTools :: forall effects.
  (Member FsRead effects, Member FsWrite effects, Member Reflect effects) =>
  AgentSpec (WorkspaceTools effects) effects -> AgentSpec (CodingTools effects) effects
withFileTools spec = spec {specTools = api {notebook = coding}}
  where
    api = specTools spec

    coding :: CodingNotebook effects (AsServerT (Eff effects))
    coding = CodingNotebook
      { haskell = haskellSync (notebook api)
      , browse = presentWith (either id Slots.present) $ syncTool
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
