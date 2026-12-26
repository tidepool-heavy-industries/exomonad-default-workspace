{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

-- | Closed worker row for typed inspection. Only fixed, authored lenses can
-- issue commands. The worker has no cell evaluator or writable file effects.
module Project.Inspect (InspectionEffects, Inspecting, settle) where

import Control.Monad.Freer (Eff, Member)
import Data.Text (Text)
import qualified Data.Text as T
import Tidepool.Inspection.Display (WorkbenchDisplay)
import Data.Void (absurd)
import Tidepool.Agent.Reply
  ( Replies, RequestScope (..), attemptReply, requestReplyOf )
import Tidepool.Agent.Watch (Watches)
import Tidepool.Effects.Authored (FsRead)
import Tidepool.Effects.Core
  ( ActorContext, Commands, Jev, Journal, Notifications, Reflect )

type InspectionEffects =
  '[Replies, Watches, FsRead, Commands, Reflect, ActorContext, Notifications, Jev, Journal]

type Inspecting effects =
  ( Member Watches effects, Member FsRead effects, Member Commands effects
  , Member Reflect effects, Member ActorContext effects, Member Notifications effects
  , Member Jev effects, Member Journal effects )

-- Resolve the active typed request here, so a model never has to retype an
-- opaque request, execution, worktree or actor reference from its handoff.
settle :: forall input output effects.
  (WorkbenchDisplay output, Member Replies effects)
  => Eff effects (RequestScope input output) -> (input -> Either Text output) -> Eff effects Text
settle getScope decide = do
  scope <- getScope
  case scope of
    RequestUnavailable issue -> pure (T.pack (show issue))
    RequestActive _ current -> case (requestReplyOf scope, decide current) of
      (Just reply, Right result) -> either (T.pack . show) absurd <$> attemptReply reply result
      (_, Left why) -> pure why
      _ -> pure (T.pack "Request closed before settlement")
