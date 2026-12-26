{-# LANGUAGE OverloadedStrings #-}

-- | A parent chooses a role explicitly. Only a coder with file tools gets
-- automatic coding advice. Additional rules compose with (<>) at the call site.
module Project.SupervisionProfiles (SupervisionRole (..), roleName, roleRules) where

import Data.Text (Text)
import Project.Watchdog (Rules, codingRules)

data SupervisionRole = Implementer | Reviewer | Researcher
  deriving (Eq, Show)

roleName :: SupervisionRole -> Text
roleName Implementer = "implementer"
roleName Reviewer = "reviewer"
roleName Researcher = "researcher"

roleRules :: SupervisionRole -> Rules
roleRules Implementer = codingRules
roleRules Reviewer = mempty
roleRules Researcher = mempty
