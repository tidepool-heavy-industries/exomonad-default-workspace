{-# LANGUAGE QuasiQuotes #-}
import Control.Monad (void)
let destination = void . respond
candidateAgent <- either (error . T.pack . show) pure =<< spawnSubagent (FreshCtx (taskContext sessionInput)) (ForkWorktree currentCheckout)
  ((defaultSpawnOptions currentModel workspaceAgentSpec)
    { spawnInstructions = Just (projectPrompt "task"), spawnLabel = Just "feature" })
candidate <- either (error . T.pack . show) pure =<< request @Candidate candidateAgent sessionInput defaultRequestOptions
forwarding <- route (result candidate) destination
