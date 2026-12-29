{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Complete stdout from an authored Git operation in the bound checkout.
module Project.CheckedGit (Runs, Attempt, git, headOid, objectId, step, require, shown) where

import Tidepool.Abort (Abort)
import Control.Monad.Freer (Eff, Member)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Project.Inspect as I
import Project.Sandbox (validOid)
import Tidepool.Actors.Exomonad (GitOid (..), Watches)
import qualified Tidepool.Command as Cmd

type Runs effects = (Member Cmd.Commands effects, Member Abort effects, Member Watches effects)
type Attempt effects a = Eff effects (Either Text a)

step :: Attempt effects a -> (a -> Attempt effects b) -> Attempt effects b
step action next = action >>= either (pure . Left) next

require :: Bool -> Text -> Either Text ()
require ok why = if ok then Right () else Left why

shown :: Show a => a -> Text
shown = T.pack . show

git :: Runs e => [Text] -> Attempt e Text
git args = fmap (fmap snd) $ I.checked $ Cmd.argv
  (["git", "--no-replace-objects", "--literal-pathspecs", "-c", "core.hooksPath=/dev/null", "-c", "commit.gpgSign=false"] ++ args)

headOid :: Runs e => Attempt e GitOid
headOid = step (git ["rev-parse", "--verify", "HEAD^{commit}"]) $ \result ->
  let value = T.strip result in pure $ do
    require (validOid value) "invalid repository HEAD"
    Right (GitOid value)

objectId :: Runs e => [Text] -> Attempt e GitOid
objectId args = step (git args) $ \out -> pure $
  GitOid (T.strip out) <$ require (validOid (T.strip out)) ("Expected Git object id. " <> T.take 500 out)
