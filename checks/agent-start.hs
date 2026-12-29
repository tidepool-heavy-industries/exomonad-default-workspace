compilerScout <- spawnSubagent
  (FreshCtx "Inspect the compiler boundary and return one concise finding.")
  SameDir
  ((defaultSpawnOptions currentModel workspaceAgentSpec)
    { spawnInstructions = Just (projectPrompt "task")
    , spawnLabel = Just "compiler-scout"
    })
introspectionScout <- spawnSubagent
  (FreshCtx "Inspect the introspection API and return one concise finding.")
  SameDir
  ((defaultSpawnOptions currentModel workspaceAgentSpec)
    { spawnInstructions = Just (projectPrompt "task")
    , spawnLabel = Just "introspection-scout"
    })
compilerRequestHandle <- request @Text compilerScout
  "Summarize the named compiler boundary in one sentence."
  defaultRequestOptions
introspectionRequestHandle <- request @Text introspectionScout
  "Summarize the public introspection contract in one sentence."
  defaultRequestOptions
