{-# LANGUAGE QuasiQuotes #-}
producerAgent <- spawnSubagent (FreshCtx "Inspect the contract and report questions as they arise.") (ForkWorktree projectHead)
  ((defaultSpawnOptions currentModel workspaceAgentSpec) { spawnInstructions = Just (projectPrompt "task"), spawnLabel = Just "producer" })
(producer, updates) <- requestWithProgress @WorkProgress @Text producerAgent "inspect contract"
  (defaultRequestOptions { requestReporting = Silent })
