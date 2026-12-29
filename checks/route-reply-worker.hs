{-# LANGUAGE QuasiQuotes #-}
import Control.Monad (void)
candidateAgent <- do
  seed <- Tidepool.Actors.Exomonad.checkpoint currentModel "route worker"
  spawned <- tryAs @SpawnError $ spawnSubagent (ForkCtx seed) (ForkWorktree currentCheckout)
    ((defaultSpawnOptions currentModel workspaceAgentSpec)
      { spawnInstructions = Just (projectPrompt "task"), spawnLabel = Just "feature" })
  releaseCheckpoint seed
  require (pure spawned)
candidate <- request @Candidate candidateAgent sessionInput defaultRequestOptions
forwarding <- route (result candidate) (void . respond)
