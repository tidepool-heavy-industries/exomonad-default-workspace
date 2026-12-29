consumerAgent <- spawnSubagent (FreshCtx "Review the producer's questions and give feedback.") (ForkWorktree projectHead)
  ((defaultSpawnOptions currentModel workspaceAgentSpec) { spawnInstructions = Just (projectPrompt "task"), spawnLabel = Just "consumer" })
consumer <- request @Text consumerAgent ([] :: Attention) defaultRequestOptions
