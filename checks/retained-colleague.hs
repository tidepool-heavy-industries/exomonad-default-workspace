-- Read each section as a separate notebook cell. Send only the lead cells
-- when working with a live colleague. The worker cells show possible replies.
-- Lead
import qualified Project.Jig as Jig
import qualified Tidepool.Agent.Contract as A
let brief = "Help count codes. Use reportProgress for a finding. If a convention is missing, respond with Left and wait for the next request. Otherwise respond with Right and the count."
Right peer <- spawnSubagent (FreshCtx brief) SameDir
  (defaultSpawnOptions Jig.lunaHigh (A.defaultWorkbenchSpec @'[Replies]))
Right (first, findings) <- requestWithProgress @Text @(Either Text Int) peer
  ("How many three-digit codes use only digits 1 through 5?" :: Text) defaultRequestOptions

-- Worker
let digits = [1..5] :: [Int]
reportProgress ("Five choices for the first digit." :: Text)

-- Lead
finding <- pollProgress findings
display (show finding)

-- Worker
respond (Left "Can a digit repeat?" :: Either Text Int)

-- Lead
question <- await (settlement first)
display (show question)
between <- observeAgent peer
display (show between)

-- Lead
-- Come back later with the missing convention. Keep the same AgentRef.
Right followUp <- request @(Either Text Int) peer
  ("All three digits must be different." :: Text) defaultRequestOptions

-- Worker
-- The earlier notebook binding is still available.
let codes = [(a,b,c) | a <- digits, b <- digits, c <- digits, a /= b, b /= c, a /= c]
respond (Right (length codes) :: Either Text Int)

-- Lead
counted <- await (settlement followUp)
display (show counted)
retirement <- stopAgent peer
display (show retirement)
