{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

module Project.Tools (WorkspaceTools, CodingTools, Toolset (..), tools, withFileTools) where

import Tidepool.Abort (Abort)
import Control.Monad.Freer (Eff, Member)
import GHC.Generics (Generic)
import Tidepool.Agent.Watch (Watches)
import Tidepool.Agent.Contract
  ( AgentSpec (..), AsServerT, HaskellTools, HaskellCell, haskellSync, haskellTools
  , KnownToolEffects, ConcurrentEffects, type (:-), Sync, Call
  , ReloadInput, ReloadError, ReloadOutcome, standardReload )
import Tidepool.Effects.Authored (FsRead, FsWrite)
import Tidepool.Effects.Core (BoundWorktree, Commands, Console, Jev, Reflect)
import Tidepool.Agent.Reply (Replies)
import qualified Tidepool.Command.Tools as Command
import qualified Project.FileTools as FileTools
import qualified Project.Shell as Shell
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
  , Member Commands effects, Member Watches effects, Member Console effects, Member Jev effects, Member Abort effects, Member Reflect effects
  , Member Replies effects, Member BoundWorktree effects
  ) =>
  WorkspaceTools effects (AsServerT (Eff effects))
tools = Toolset {notebook = haskellTools, shell = Shell.tools, review = ReviewTools.tools, reload = standardReload}

-- The coding notebook and file tools share one context-ordered lane. Retain
-- the installed shell, review, reload and lifecycle hooks for this actor.
data CodingNotebook effects mode = CodingNotebook
  { haskell :: mode :- Sync (HaskellCell effects)
  , files :: FileTools.FileTools mode
  }
  deriving (Generic)

withFileTools :: forall effects.
  (Member FsRead effects, Member Abort effects, Member FsWrite effects, Member Reflect effects) =>
  AgentSpec (WorkspaceTools effects) effects -> AgentSpec (CodingTools effects) effects
withFileTools spec = spec {specTools = api {notebook = coding}}
  where
    api = specTools spec

    coding :: CodingNotebook effects (AsServerT (Eff effects))
    coding = CodingNotebook
      { haskell = haskellSync (notebook api)
      , files = FileTools.tools
      }
