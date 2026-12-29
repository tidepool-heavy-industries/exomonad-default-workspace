{-# LANGUAGE QuasiQuotes #-}
let question = Question "source-choice" (DesignQuestion
      "plans/component.md" sourceHead "Choose a source" [] [] ["implementation"])
expertAgent <- spawnSubagent (FreshCtx (questionFinding (questionDetails question))) (ForkWorktree projectHead)
  ((defaultSpawnOptions currentModel workspaceAgentSpec)
    { spawnInstructions = Just (projectPrompt "specialist"), spawnLabel = Just "source-expert" })
(expert, _updates) <- requestWithProgress @WorkProgress @DesignAnswer expertAgent
  (questionDetails question) defaultRequestOptions
let interviewItems = [AwaitAnswer question expert]
