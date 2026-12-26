import qualified Project.SupervisionProfiles as Profiles
import qualified Project.Watchdog as Watchdog

let reviewer = Profiles.roleRules Profiles.Reviewer
let assigned = Watchdog.stayWithin ["src/Scope.hs"] <> Profiles.roleRules Profiles.Implementer
let checks = [ null (Watchdog.names reviewer)
             , null (Watchdog.names (Profiles.roleRules Profiles.Researcher))
             , Watchdog.names assigned == "stay_within" : Watchdog.names Watchdog.codingRules
             , Watchdog.names (mempty <> assigned <> mempty) == Watchdog.names assigned ]
True <- pure (and checks)
(Profiles.roleName Profiles.Reviewer, Watchdog.names reviewer, Watchdog.names assigned)
