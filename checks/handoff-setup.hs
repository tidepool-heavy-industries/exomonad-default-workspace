{-# LANGUAGE QuasiQuotes #-}
let leftTask = (task "left" "Deliver the component" ["component source"] "read final source" sourceHead)
      { planPath = "plans/component.md", rationale = "Exercise typed subtree handoff" }
let rightTask = leftTask { taskName = "right" }
leftAgent <- spawnSubagent (FreshCtx (taskContext leftTask)) (ForkWorktree projectHead)
  ((defaultSpawnOptions currentModel workspaceAgentSpec) { spawnInstructions = Just (projectPrompt "task"), spawnLabel = Just (taskName leftTask) })
(left, leftProgress) <- requestWithProgress @WorkProgress @Delivery leftAgent leftTask
  (defaultRequestOptions { requestReporting = Silent })
rightAgent <- spawnSubagent (FreshCtx (taskContext rightTask)) (ForkWorktree projectHead)
  ((defaultSpawnOptions currentModel workspaceAgentSpec) { spawnInstructions = Just (projectPrompt "task"), spawnLabel = Just (taskName rightTask) })
(right, rightProgress) <- requestWithProgress @WorkProgress @Delivery rightAgent rightTask
  (defaultRequestOptions { requestReporting = Silent })
