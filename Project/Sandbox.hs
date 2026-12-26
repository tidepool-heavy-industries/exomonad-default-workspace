{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Run an authored argv against only the named files at a Git revision.
-- The caller selects the runner. No checkout, index or host temp directory
-- is mounted in the process that runs candidate code.
module Project.Sandbox (runAt, python, sourcePath) where

import Control.Monad.Freer (Eff, Member)
import Data.Char (isAlphaNum)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Project.Lenses as L
import Tidepool.Actors.Exomonad (GitOid, Watches, renderGitOid)
import qualified Tidepool.Command as Cmd

type Runs e = (Member Cmd.Commands e, Member Watches e)
type Result = Either Text (Cmd.Job, Text)

-- Only select literal paths. Subtrees are checked again during extraction.
sourcePath :: Text -> Bool
sourcePath path = L.relative path == Right path &&
  all (`notElem` [".exomonad", ".git", ".agents"]) (T.splitOn "/" path)

runAt :: Runs e => GitOid -> [Text] -> [Text] -> Eff e Result
runAt revision roots args
  | T.length rev /= 40 || not (T.all (\c -> T.any (== c) "0123456789abcdef") rev) =
      pure (Left "Supply a full commit ID.")
  | null roots || not (all sourcePath roots) = pure (Left "Select literal source paths.")
  | null args = pure (Left "Select a runner.")
  | otherwise = Cmd.quiet $ do
      tmp <- command ["mktemp", "/tmp/exomonad-XXXXXXXXXXXX"]
      case tmp >>= archiveName . snd of
        Left problem -> pure (Left problem)
        Right file -> do
          packed <- command (["git", "--no-replace-objects", "--literal-pathspecs", "archive",
                              "--format=tar", "--output=" <> file, rev, "--"] ++ roots)
          result <- case packed of
            Left why -> pure (Left why)
            Right _ -> command (isolated file rev args)
          cleanup <- command ["rm", "--", file]
          pure $ case cleanup of
            Left why -> Left (either (<> "\n") (const "") result <> "Archive cleanup failed. " <> why)
            Right _ -> result
  where rev = renderGitOid revision

archiveName :: Text -> Either Text Text
archiveName raw =
  let file = T.strip raw in case T.stripPrefix "/tmp/exomonad-" file of
    Just suffix | T.length suffix == 12 && T.all isAlphaNum suffix -> Right file
    _ -> Left "Unexpected temporary archive path."

-- Keep sandbox lifetimes within the command owner's memory and cleanup limits.
-- All file extraction and candidate execution share one disposable namespace.
command :: Runs e => [Text] -> Eff e Result
command args = do
  started <- Cmd.tryStart (Cmd.withMemory (Cmd.MiB 512) (Cmd.argv args))
  case started of
    Left problem -> pure (Left (Cmd.renderCommandError problem))
    Right job -> do
      result <- Cmd.await job
      pure $ case (Cmd.stdout result, Cmd.commandCleanup (Cmd.commandResult result)) of
        (Right output, Cmd.CommandClean) -> Right (job, output)
        (out, cleanup) -> Left (T.pack (show (job, cleanup)) <> " " <>
          maybe (either (T.pack . show) id out) (T.takeEnd 1200) (Cmd.failure result))

python :: [Text]
python = ["/run/current-system/sw/bin/python3", "-I", "-B"]

isolated :: Text -> Text -> [Text] -> [Text]
isolated archive revision args =
  ["/run/current-system/sw/bin/timeout", "--kill-after=5", "90",
   "/run/current-system/sw/bin/bwrap", "--die-with-parent", "--new-session",
   "--unshare-all", "--unshare-user", "--unshare-net",
   "--cap-drop", "ALL", "--clearenv", "--ro-bind", "/nix/store", "/nix/store",
   "--ro-bind", "/run/current-system", "/run/current-system",
   "--symlink", "/run/current-system/sw/bin/sh", "/bin/sh",
   "--ro-bind-try", "/usr/bin/env", "/usr/bin/env",
   "--proc", "/proc", "--dev", "/dev", "--tmpfs", "/tmp", "--tmpfs", "/work",
   "--ro-bind", archive, "/source.tar", "--chdir", "/work",
   "--setenv", "HOME", "/tmp", "--setenv", "PYTHONDONTWRITEBYTECODE", "1",
   "--setenv", "PATH", "/run/current-system/sw/bin",
   "--"] ++ python ++ ["-c", unpackSource, revision] ++ args

-- Git puts the exact commit in the archive's global PAX header. Never
-- extract through links. argv stays data even for paths containing spaces.
unpackSource :: Text
unpackSource = T.unlines
  [ "import os, pathlib, sys, tarfile"
  , "with tarfile.open('/source.tar', 'r:') as tree:"
  , "    for item in tree:"
  , "        if not (item.isdir() or item.isfile()) or {'.git','.exomonad','.agents'} & set(pathlib.PurePath(item.name).parts):"
  , "            raise ValueError('unsupported archive entry: ' + item.name)"
  , "    if tree.pax_headers.get('comment') != sys.argv[1]: raise ValueError('wrong archive revision')"
  , "    tree.extractall(filter='data')"
  , "os.execvp(sys.argv[2], sys.argv[2:])" ]
