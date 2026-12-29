{-# LANGUAGE QuasiQuotes #-}
leftAgent <- spawnSubagent (FreshCtx "Inspect the left side and report your findings.") (ForkWorktree projectHead)
  ((defaultSpawnOptions currentModel workspaceAgentSpec) { spawnInstructions = Just (projectPrompt "task"), spawnLabel = Just "left" })
(left, leftProgress) <- requestWithProgress @WorkProgress @Text leftAgent "left" defaultRequestOptions
rightAgent <- spawnSubagent (FreshCtx "Inspect the right side and report your findings.") (ForkWorktree projectHead)
  ((defaultSpawnOptions currentModel workspaceAgentSpec) { spawnInstructions = Just (projectPrompt "task"), spawnLabel = Just "right" })
(right, rightProgress) <- requestWithProgress @WorkProgress @Text rightAgent "right" defaultRequestOptions
