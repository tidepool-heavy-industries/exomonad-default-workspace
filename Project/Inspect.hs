{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

-- | Closed worker row for typed inspection. Only fixed, authored lenses can
-- issue commands. The worker has no cell evaluator or writable file effects.
module Project.Inspect (InspectionEffects, Inspecting, settle, checked, cleanupChecks) where

import Tidepool.Abort (Abort, tryAs)
import Control.Monad.Freer (Eff, Member)
import Data.Either (isLeft)
import Data.Text (Text)
import qualified Data.Text as T
import Tidepool.Inspection.Display (WorkbenchDisplay)
import Data.Void (absurd)
import Tidepool.Agent.Reply
  ( Replies, RequestScope (..), reply, ReplyError, requestReplyOf )
import Tidepool.Agent.Watch (Watches)
import qualified Tidepool.Command as Cmd
import Tidepool.Effects.Authored (FsRead)
import Tidepool.Effects.Core
  ( ActorContext, Commands, Jev, Journal, Notifications, Reflect )

type InspectionEffects =
  '[Replies, Watches, FsRead, Commands, Reflect, ActorContext, Notifications, Jev, Journal, Abort]

type Inspecting effects =
  ( Member Watches effects, Member FsRead effects, Member Abort effects, Member Commands effects
  , Member Reflect effects, Member ActorContext effects, Member Notifications effects
  , Member Jev effects, Member Journal effects )

-- Resolve the active typed request here, so a model never has to retype an
-- opaque request, execution, worktree or actor reference from its handoff.
settle :: forall input output effects.
  (WorkbenchDisplay output, Member Abort effects, Member Replies effects)
  => Eff effects (RequestScope input output) -> (input -> Either Text output) -> Eff effects Text
settle getScope decide = do
  scope <- getScope
  case scope of
    RequestUnavailable issue -> pure (T.pack (show issue))
    RequestActive _ current -> case (requestReplyOf scope, decide current) of
      (Just target, Right result) -> either (T.pack . show) absurd <$> tryAs @ReplyError (reply target result)
      (_, Left why) -> pure why
      _ -> pure (T.pack "Request closed before settlement")

-- Both Git and the private check runner require clean, complete stdout.
-- A watch can resolve before the job owner observes resource release.
-- Refresh only that job, once, after capturing a successful stdout stream.
checked :: (Member Commands e, Member Abort e, Member Watches e)
        => Cmd.Command -> Eff e (Either Text (Cmd.Job, Text))
checked command = do
  started <- tryAs @Cmd.CommandError $ Cmd.start command
  case started of
    Left issue -> pure (Left (Cmd.renderCommandError issue))
    Right job -> do
      result <- Cmd.await job
      let initial = Cmd.commandResult result
          problem issue = Left (T.pack (show job) <> " " <> issue)
      case Cmd.stdout result of
        Left issue -> pure $ problem (T.pack (show (Cmd.commandCleanup initial)) <> " " <>
          maybe (T.pack (show issue)) (T.takeEnd 1200) (Cmd.failure result))
        Right out -> do
          released <- confirm initial (tryAs @Cmd.CommandError (Cmd.status job))
          pure $ either problem (const (Right (job,out))) released

confirm :: Applicative f => Cmd.CommandResult -> f (Either Cmd.CommandError Cmd.CommandStatus) -> f (Either Text ())
confirm first refresh = case first of
  Cmd.CommandResult (Cmd.CommandExited 0) Cmd.CommandClean -> pure (Right ())
  Cmd.CommandResult (Cmd.CommandExited 0) Cmd.CommandRetained -> either (Left . Cmd.renderCommandError) validate <$> refresh
  _ -> pure (refused (Cmd.CommandFinished first))
  where
    validate (Cmd.CommandFinished (Cmd.CommandResult (Cmd.CommandExited 0) Cmd.CommandClean)) = Right ()
    validate current = refused current
    refused current = Left ("Successful exit and resource release unconfirmed. " <> T.pack (show current))

cleanupChecks :: [(Text,Bool)]
cleanupChecks =
  [ ("already released needs no refresh", confirm clean Nothing == Just (Right ()))
  , ("late release", confirm retained (Just (Right (done clean))) == Just (Right ()))
  , ("a retained success needs the observation", confirm retained Nothing == Nothing)
  , ("refresh refused", maybe False isLeft (confirm retained (Just (Left Cmd.CommandJobNotFound))))
  , ("still retained", refused retained retained)
  , ("outcome changed", refused retained failure)
  , ("cleanup unknown", refused retained unknown)
  , ("unknown cannot use fresh exit", refused unknown clean)
  , ("exit failure cannot use fresh exit", refused failure clean) ]
  where
    clean = Cmd.CommandResult (Cmd.CommandExited 0) Cmd.CommandClean
    retained = Cmd.CommandResult (Cmd.CommandExited 0) Cmd.CommandRetained
    unknown = Cmd.CommandResult (Cmd.CommandExited 0) (Cmd.CommandCleanupUnknown "unknown")
    failure = Cmd.CommandResult (Cmd.CommandExited 1) Cmd.CommandClean
    done = Cmd.CommandFinished
    refused first next = maybe False isLeft (confirm first (Just (Right (done next))))
