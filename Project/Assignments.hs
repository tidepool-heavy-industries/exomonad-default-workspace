{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Convert a proposed decomposition to disjoint, executable capabilities
-- before admitting any worker. The model never supplies a command.
module Project.Assignments
  ( Batch (..), AssignmentSpec (..)
  , Plan, prepare, revision, workers, integrated
  , Assignment, job, mayCreate, suite, permits, offlineChecks
  ) where

import Data.Either (isLeft, isRight)
import Data.List (nub, sort)
import Data.Text (Text)
import qualified Data.Text as T
import Exomonad.Contrib.Types (Task)
import qualified Exomonad.Contrib.Types as Work
import GHC.Generics (Generic)
import qualified Project.CandidateChecks as C
import qualified Project.Sandbox as Box
import Project.Work (task)
import Tidepool.Actors.Exomonad (GitOid (..), renderGitOid)
import Tidepool.Aeson.FromJSON (FromJSON)
import Tidepool.Agent.Contract (JsonSchema)

data Batch = Batch
  { base :: GitOid, assignments :: [AssignmentSpec], integrationChecks :: [C.CheckSpec] }
  deriving Generic
instance FromJSON Batch
instance JsonSchema Batch

data AssignmentSpec = AssignmentSpec
  { name :: Text, objective :: Text, ownedPaths :: [Text]
  , allowCreate :: Bool, checks :: [C.CheckSpec] }
  deriving Generic
instance FromJSON AssignmentSpec
instance JsonSchema AssignmentSpec

data Plan = Plan GitOid [Assignment] C.Suite
data Assignment = Assignment Task Bool C.Suite deriving (Show, Eq)

revision :: Plan -> GitOid
revision (Plan rev _ _) = rev

workers :: Plan -> [Assignment]
workers (Plan _ ws _) = ws

integrated :: Plan -> C.Suite
integrated (Plan _ _ combined) = combined

job :: Assignment -> Task
job (Assignment work _ _) = work

mayCreate :: Assignment -> Bool
mayCreate (Assignment _ create _) = create

suite :: Assignment -> C.Suite
suite (Assignment _ _ selected) = selected

permits :: Assignment -> Text -> Bool
permits grant file = file `elem` Work.ownedPaths (job grant)

prepare :: C.Catalog -> Batch -> Either Text Plan
prepare catalog (Batch start specs final) = do
  let names = map name specs
      paths = concatMap ownedPaths specs
      overlaps file other = file /= other && C.within file other
      unique xs = nub xs == xs
  need (Box.validOid (renderGitOid start)) "Supply the full base commit."
  -- The installed model pool admits one lead and six simultaneous workers.
  need (not (null specs) && length specs <= 6) "Choose one to six assignments."
  need (unique (map T.strip names)) "Choose distinct assignment names."
  need (unique paths && not (any (\p -> any (overlaps p) paths) paths))
    "Each file must have one owner. Choose disjoint paths."
  parts <- traverse grant specs
  Plan start parts <$> C.resolve catalog paths final
  where
    grant (AssignmentSpec label goal files create selected) = do
      need (all (not . T.null . T.strip) [label, goal]) "Name each assignment and give its objective."
      need (not (null files)) "Name the files each worker owns."
      mapM_ (\f -> need (editable f) ("Outside editable files: " <> f)) files
      tests <- C.resolve catalog files selected
      let brief = (if create then "Creation permitted. " else "Edit existing files. ")
            <> "submit_candidate runs " <> T.intercalate ", " (map C.target selected) <> " on the exact tip. It handles respond and constructs the typed candidate. Reply submitted ends your work."
      pure (Assignment (task label goal (sort files) brief start) create tests)
    editable path = Box.sourcePath path && C.editable catalog path &&
      all (`notElem` [".gitattributes", ".gitmodules"]) (T.splitOn "/" path)
    need ok why = if ok then Right () else Left why

offlineChecks :: [(Text, Bool)]
offlineChecks =
  [ ("dynamic decomposition", isRight (run pair))
  , ("implementation and test", either (const False) scope (run [library]))
  , ("new file", either (const False) (all mayCreate . workers) (run [new]))
  , ("paths collide", isLeft (run [library, other {ownedPaths = ["lib/api.py"]}]))
  , ("file vs ancestor", isLeft (run [library, other {ownedPaths = ["lib"]}]))
  , ("same worker twice", isLeft (run [library, library {ownedPaths = ["new.py"]}]))
  , ("repeated member", isLeft (run [other {ownedPaths = ["x","x"]}]))
  , ("alias", isLeft (run [other {ownedPaths = ["lib/../x"]}]))
  , ("empty", isLeft (run []))
  , ("no files", isLeft (run [other {ownedPaths = []}]))
  , ("no goals", isLeft (run [other {objective = "   "}]))
  , ("no checks", isLeft (run [other {checks = []}]))
  , ("no integrated checks", isLeft (prepare C.pythonProject (Batch rev pair [])))
  , ("unknown runner", isLeft (run [other {checks = [C.CheckSpec C.ProjectTarget "unknown"]}]))
  , ("profile authority", isLeft (prepare (C.pythonProject {C.editable = C.within "lib"}) (Batch rev pair [test])))
  , ("no runtime metadata", all (\p -> isLeft (run [other {ownedPaths = [p]}]))
      [".git/config",".exomonad/AgentSpec.hs","lib/.gitattributes",".gitmodules"])
  ]
  where
    rev = GitOid (T.replicate 40 "c")
    run parts = prepare C.pythonProject (Batch rev parts [test])
    test = C.CheckSpec C.PythonUnittest "tests/test_api.py"
    library = AssignmentSpec "lib" "fix" ["lib/api.py", "tests/test_api.py"] False [test]
    other = AssignmentSpec "cli" "cover" ["cli.py"] False [test]
    new = other {allowCreate = True}
    pair = [library,other]
    scope plan = case workers plan of
      [w] -> permits w "lib/api.py" && permits w "tests/test_api.py" && not (permits w "cli.py")
      _ -> False
