{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Check names and targets are model inputs. The installed workbench supplies
-- executable arguments, additional source directories and write authority.
module Project.CandidateChecks
  ( CheckSpec (..), Runner (..), Catalog (..), pythonProject, within
  , Suite, requiredFiles, resolve, runChecks, TestReceipt, testCount, summary, checks
  ) where

import Tidepool.Abort (Abort)
import Control.Monad.Freer (Eff, Member)
import Data.Char (isAlpha, isAlphaNum)
import Data.List (nub, sort)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import qualified Project.Sandbox as Box
import Tidepool.Actors.Exomonad (GitOid, Watches, renderGitOid)
import Tidepool.Aeson.FromJSON (FromJSON(..), Result(..), decode, withText)
import Tidepool.Aeson.Value (object, (.=))
import Tidepool.Agent.Contract (JsonSchema(..))
import qualified Tidepool.Command as Cmd

data Runner = PythonUnittest | ProjectTarget deriving (Show, Eq)
instance FromJSON Runner where
  parseJSON = withText "runner" $ \name -> case name of
    "unittest" -> Success PythonUnittest
    "project" -> Success ProjectTarget
    _ -> Error "Choose unittest or a registered project target."
instance JsonSchema Runner where
  jsonSchema _ = object ["type" .= ("string" :: Text), "enum" .= (["unittest", "project"] :: [Text])]

data CheckSpec = CheckSpec { runner :: Runner, target :: Text } deriving (Eq, Show, Generic)
instance FromJSON CheckSpec
instance JsonSchema CheckSpec

-- A catalog is ordinary authored Haskell. It has no model decoder.
data Catalog = Catalog
  { editable :: Text -> Bool
  , sources :: [Text] -> [Text]
  , registered :: [(Text, [Text])]
  }

within :: Text -> Text -> Bool
within root path = path == root || (root <> "/") `T.isPrefixOf` path

-- A top-level package includes its own import dependencies. Projects with
-- sibling packages can explicitly add those directories to 'sources'.
pythonProject :: Catalog
pythonProject = Catalog Box.sourcePath (nub . map (T.takeWhile (/= '/'))) []

data Suite = Suite [Text] [(CheckSpec, [Text])] deriving (Show, Eq)

requiredFiles :: Suite -> [Text]
requiredFiles (Suite _ plans) = [file | (CheckSpec PythonUnittest file, _) <- plans]

resolve :: Catalog -> [Text] -> [CheckSpec] -> Either Text Suite
resolve catalog owned specs = do
  require (not (null specs) && nub specs == specs) "Supply distinct, nonempty checks."
  plans <- traverse prepare specs
  let paths = owned ++ [path | CheckSpec PythonUnittest path <- specs]
      roots = sources catalog paths
  require (not (null roots) && all Box.sourcePath roots && all (\p -> any (`within` p) roots) paths)
    "The selected source roots do not cover the assignment and its checks."
  pure (Suite roots (zip specs plans))
  where
    prepare (CheckSpec PythonUnittest path) = do
      require (validTest path) "Use a checkout-relative Python test file, e.g. tests/test_api.py."
      pure (Box.python ++ ["-c", unittest, path])
    prepare (CheckSpec ProjectTarget name) = case [argv | (key,argv) <- registered catalog, key == name] of
      [argv@(_:_)] | not (T.null (T.strip name)) -> Right argv
      _ -> Left ("Unknown or ambiguous registered check " <> name)

validTest :: Text -> Bool
validTest path = Box.sourcePath path && case T.stripSuffix ".py" path of
  Just name -> all identifier (T.splitOn "/" name)
  _ -> False
  where
    identifier component = case T.uncons component of
      Just (c,rest) -> (isAlpha c || c == '_') && T.all (\x -> isAlphaNum x || x == '_') rest
      _ -> False

-- A successful exit alone cannot certify that any selected case ran.
data Report = Report { selected :: [Text], passed :: [Text] } deriving Generic
instance FromJSON Report

data TestReceipt = Receipt GitOid [(CheckSpec, Cmd.Job, [Text])] deriving (Eq, Show)

testCount :: TestReceipt -> Int
testCount (Receipt _ rows) = sum [length names | (_, _, names) <- rows]

summary :: TestReceipt -> Text
summary (Receipt rev rows) = renderGitOid rev <> "  " <> T.intercalate ", "
  [target spec <> " " <> T.pack (show (length names)) <> " passed (" <> T.pack (show job) <> ")"
  | (spec, job, names) <- rows]

runChecks :: (Member Cmd.Commands e, Member Abort e, Member Watches e) => GitOid -> Suite -> Eff e (Either Text TestReceipt)
runChecks rev (Suite roots plans) = go [] plans
  where
    go acc [] = pure (Right (Receipt rev (reverse acc)))
    go acc ((spec, argv):rest) = do
      result <- Box.runAt rev roots argv
      case result >>= confirm spec of
        Left issue -> pure (Left (target spec <> " at " <> renderGitOid rev <> " failed. " <> issue))
        Right row -> go (row:acc) rest
    confirm spec (job, out)
      | Just report <- decode out = do
          names <- counted report
          pure (spec, job, names)
      | otherwise = Left ("Missing test report from " <> T.pack (show job))

counted :: Report -> Either Text [Text]
counted (Report expected actual) = do
  require (not (null expected) && all (not . T.null . T.strip) expected
    && length (nub expected) == length expected && sort actual == sort expected)
    "Expected a nonempty selection with one success per case."
  pure actual

require :: Bool -> Text -> Either Text ()
require True _ = Right ()
require False issue = Left issue

-- Use Python's own loader and result protocol, including dynamic test names.
-- Reserve stdout for the machine report and keep diagnostics on stderr.
unittest :: Text
unittest = T.unlines
  [ "import contextlib, importlib, json, os, sys, unittest"
  , "class Counted(unittest.TextTestResult):"
  , "    def addSuccess(self, case):"
  , "        super().addSuccess(case)"
  , "        successes.append(case.id())"
  , "def leaves(suite):"
  , "    for item in suite:"
  , "        if isinstance(item, unittest.TestSuite): yield from leaves(item)"
  , "        else: yield item.id()"
  , "successes = []"
  , "path = sys.argv[1]"
  , "sys.path[:0] = [os.getcwd(), os.path.abspath(os.path.dirname(path))]"
  , "with contextlib.redirect_stdout(sys.stderr):"
  , "    module = importlib.import_module(path[:-3].replace('/', '.'))"
  , "    if getattr(module, '__file__', None) != os.path.abspath(path):"
  , "        sys.exit('Test module shadowed: ' + path)"
  , "    suite = unittest.defaultTestLoader.loadTestsFromModule(module)"
  , "    names = list(leaves(suite))"
  , "    result = unittest.TextTestRunner(resultclass=Counted).run(suite)"
  , "if not result.wasSuccessful() or result.skipped: sys.exit(1)"
  , "print(json.dumps(dict(selected=names, passed=successes)))" ]

checks :: [(Text, Bool)]
checks =
  [ ("implementation and test", ok (run [unit]))
  , ("project registration", ok (run [registeredCheck]))
  , ("unknown target", bad (run [CheckSpec ProjectTarget "other"]))
  , ("no argv from worker", bad (run [CheckSpec PythonUnittest "-c.py"]))
  , ("missing suite", bad (run []))
  , ("no duplicate specs", bad (run [unit,unit]))
  , ("no traversal", bad (run [CheckSpec PythonUnittest "../test.py"]))
  , ("no empty tests", bad (counted (Report [] [])))
  , ("skip", bad (counted (Report ["a","b"] ["a"])))
  , ("duplicate", bad (counted (Report ["a","a"] ["a","a"])))
  , ("substitution", bad (counted (Report ["a"] ["b"])))
  , ("all selected", counted (Report ["b","a"] ["a","b"]) == Right ["a","b"]) ]
  where
    unit = CheckSpec PythonUnittest "tests/test_api.py"
    registeredCheck = CheckSpec ProjectTarget "example"
    run = resolve (pythonProject {registered = [("example", ["run-tests"])]}) ["src/api.py","tests/test_api.py"]
    ok = either (const False) (const True)
    bad = not . ok
