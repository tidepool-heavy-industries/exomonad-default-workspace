{-# LANGUAGE QuasiQuotes #-}
import Control.Monad (void)
candidateAgent <- do
  seed <- either (error . T.pack . show) pure =<< Tidepool.Actors.Exomonad.checkpoint currentModel "route worker"
  spawned <- spawnSubagent (ForkCtx seed) (ForkWorktree currentCheckout)
    ((defaultSpawnOptions currentModel workspaceAgentSpec)
      { spawnInstructions = Just (projectPrompt "task"), spawnLabel = Just "feature" })
  either (error . T.pack . show) pure =<< releaseCheckpoint seed
  either (error . T.pack . show) pure spawned
candidate <- either (error . T.pack . show) pure =<< request @Candidate candidateAgent sessionInput defaultRequestOptions
forwarding <- route (result candidate) (void . respond)
