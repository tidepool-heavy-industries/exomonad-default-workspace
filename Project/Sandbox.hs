{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Run an authored argv against only the named files at a Git revision.
-- The caller selects the runner. No checkout, index or host temp directory
-- is mounted in the process that runs candidate code.
module Project.Sandbox (runAt, python, sourcePath, validOid) where

import Control.Monad.Freer (Eff, Member)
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

validOid :: Text -> Bool
validOid oid = T.length oid == 40 && T.all (\c -> T.any (== c) "0123456789abcdef") oid

runAt :: Runs e => GitOid -> [Text] -> [Text] -> Eff e Result
runAt revision roots args
  | not (validOid rev) = pure (Left "Supply a full commit ID.")
  | null roots || not (all sourcePath roots) = pure (Left "Select literal source paths.")
  | null args = pure (Left "Select a runner.")
  | otherwise = Cmd.quiet $ command $
      ["/run/current-system/sw/bin/timeout", "--kill-after=5", "90"] ++ python ++
      ["-c", snapshot, rev, T.pack (show (length roots))] ++ roots ++ isolated ++ args
  where rev = renderGitOid revision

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

isolated :: [Text]
isolated =
  ["/run/current-system/sw/bin/bwrap", "--die-with-parent", "--new-session",
   "--unshare-all", "--unshare-user", "--unshare-net",
   "--cap-drop", "ALL", "--clearenv", "--ro-bind", "/nix/store", "/nix/store",
   "--ro-bind", "/run/current-system", "/run/current-system",
   "--symlink", "/run/current-system/sw/bin/sh", "/bin/sh",
   "--ro-bind-try", "/usr/bin/env", "/usr/bin/env",
   "--proc", "/proc", "--dev", "/dev", "--tmpfs", "/tmp", "--tmpfs", "/work",
   "--chdir", "/work",
   "--setenv", "HOME", "/tmp", "--setenv", "PYTHONDONTWRITEBYTECODE", "1",
   "--setenv", "PATH", "/run/current-system/sw/bin",
   "--"] ++ python ++ ["-c", unpackSource]

-- git archive applies export attributes and checkout filters. Read exactly
-- the selected blobs instead. Pass an unnamed file to bwrap and extract only
-- in the private tmpfs. No named archive survives cancellation or failure.
snapshot :: Text
snapshot = T.unlines
  [ "import os, subprocess, sys, tempfile"
  , "rev, count = sys.argv[1:3]"
  , "boundary = 3 + int(count)"
  , "roots, launch = sys.argv[3:boundary], sys.argv[boundary:]"
  , "git = ['git', '--no-replace-objects', '--literal-pathspecs']"
  , "if subprocess.check_output(git + ['cat-file', '-t', rev]) != b'commit\\n':"
  , "    raise ValueError('source revision must be a commit')"
  , "tree = subprocess.check_output(git + ['ls-tree', '-rz', rev, '--'] + roots)"
  , "oids, names = [], set()"
  , "for item in tree.removesuffix(b'\\0').split(b'\\0'):"
  , "    meta, path = item.split(b'\\t', 1)"
  , "    mode, kind, oid = meta.split()"
  , "    if kind != b'blob' or mode not in (b'100644', b'100755'):"
  , "        raise ValueError('select only regular files: ' + os.fsdecode(path))"
  , "    oids.append(oid)"
  , "    parts = os.fsdecode(path).split('/')"
  , "    names.update('/'.join(parts[:i+1]) for i in range(len(parts)))"
  , "if set(roots) - names: raise ValueError('missing sources: ' + repr(set(roots) - names))"
  , "with tempfile.TemporaryFile() as source:"
  , "    source.write(tree)"
  , "    source.flush()"
  , "    subprocess.run(git + ['cat-file', '--batch'], input=b'\\n'.join(oids)+b'\\n', stdout=source, check=True)"
  , "    source.seek(0)"
  , "    fd = source.fileno()"
  , "    os.set_inheritable(fd, True)"
  , "    launch[1:1] = ['--ro-bind-data', str(fd), '/source']"
  , "    os.execv(launch[0], launch + [str(len(tree))])" ]

unpackSource :: Text
unpackSource = T.unlines
  [ "import os, pathlib, sys"
  , "with open('/source', 'rb') as f:"
  , "    tree = f.read(int(sys.argv.pop()))"
  , "    for item in tree.removesuffix(b'\\0').split(b'\\0'):"
  , "        meta, raw = item.split(b'\\t', 1)"
  , "        mode, kind, oid = meta.split()"
  , "        path = pathlib.Path(os.fsdecode(raw))"
  , "        if path.is_absolute() or {'..','.git','.exomonad','.agents'} & set(path.parts):"
  , "            raise ValueError('invalid source path')"
  , "        actual, typ, size = f.readline().split()"
  , "        if (actual, typ) != (oid, kind): raise ValueError('unexpected object')"
  , "        path.parent.mkdir(parents=True, exist_ok=True)"
  , "        with path.open('xb') as out:"
  , "            left = int(size)"
  , "            while left:"
  , "                buf = f.read(min(left, 65536))"
  , "                if not buf: raise EOFError('short blob')"
  , "                left -= out.write(buf)"
  , "        path.chmod(int(mode, 8) & 0o777)"
  , "        if f.read(1) != b'\\n': raise ValueError('missing blob separator')"
  , "    if f.read(1): raise ValueError('extra objects')"
  , "os.execvp(sys.argv[1], sys.argv[1:])" ]
