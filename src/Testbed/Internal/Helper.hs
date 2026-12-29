-- |
-- Portability: Linux
--
-- Internal, and may change in any release. The helper of a workspace: a small
-- shell script beside the tests, which cleans up when they end, however they end.
--
-- It reads lines from a pipe whose other end only the tests hold. When that end
-- closes, the helper kills the programs that it was told of, removes their
-- containers and the folder of the workspace, and ends. The kernel closes the
-- pipe when the tests die, so there is one way to clean up, and it is the same
-- after @kill -9@ as after a test that passes.
--
-- What must hold, and what the model in the tests checks over every order of
-- events:
--
-- * a program runs only after the helper knows of it;
-- * nobody signals a number that may belong to another process: a process is
--   reaped, which frees its number, only after the helper was told to forget it,
--   or after the helper has ended.
--
-- When the tests die, the first process of the system reaps the programs that end
-- by themselves in the moment before the helper kills the others. The helper may
-- then signal a free number. It is not a new process's: Linux hands the numbers
-- out in a circle.
module Testbed.Internal.Helper
  ( Helper,
    startHelper,
    Message (..),
    tell,
    closeHelper,
    waitHelper,
  )
where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, modifyMVar_, newEmptyMVar, newMVar, putMVar, readMVar, withMVar)
import Control.Exception (IOException, mask_, try, uninterruptibleMask_)
import Control.Monad (void)
import System.Exit (ExitCode)
import System.IO (Handle, IOMode (ReadWriteMode), hClose, hFlush, hPutStr, openFile)
import System.Posix.Types (ProcessID)
import System.Process (CreateProcess (..), StdStream (..), createProcess, getPid, proc, waitForProcess)
import Testbed.Internal.System (whenEnded)

data Helper = Helper
  { -- | the pipe to it, until the workspace ends
    pipe :: MVar (Maybe Handle),
    ended :: MVar ExitCode
  }

data Message
  = -- | where the program @podman@ is, before the first container
    Podman FilePath
  | -- | a group of processes, before its program runs
    Group ProcessID
  | -- | a group whose processes have all ended
    GroupEnded ProcessID
  | -- | the name of a container, before it is made
    Container String
  | -- | a container that is no more
    ContainerEnded String

-- | Start the helper of a folder, which it removes in the end.
startHelper :: FilePath -> [(String, String)] -> IO Helper
startHelper folder environment = mask_ $ do
  -- not the output of the tests: whoever reads that would wait for the helper
  nowhere <- openFile "/dev/null" ReadWriteMode
  (input, _, _, process) <-
    createProcess
      (proc "/bin/sh" ["-c", script, "testbed-helper", folder])
        { std_in = CreatePipe,
          std_out = UseHandle nowhere,
          std_err = UseHandle nowhere,
          cwd = Just "/",
          env = Just environment,
          -- out of reach of Ctrl-C in the terminal of the tests
          new_session = True
        }
  ended <- newEmptyMVar
  void . forkIO $ do
    mapM_ whenEnded =<< getPid process
    putMVar ended =<< waitForProcess process
  pipe <- newMVar input
  pure Helper {pipe, ended}

-- | Tell the helper something. False if the workspace has ended.
tell :: Helper -> Message -> IO Bool
tell helper message = withMVar helper.pipe $ \case
  Nothing -> pure False
  Just input -> uninterruptibleMask_ $ do
    hPutStr input (line <> "\n")
    hFlush input
    pure True
  where
    line = case message of
      Podman path -> "podman " <> path
      Group number -> "group " <> show number
      GroupEnded number -> "group-ended " <> show number
      Container name -> "container " <> name
      ContainerEnded name -> "container-ended " <> name

-- | Let the helper clean up. It does so whether anyone waits for it or not.
closeHelper :: Helper -> IO ()
closeHelper helper = modifyMVar_ helper.pipe $ \input -> do
  -- an error means that the helper is dead, which 'waitHelper' tells
  mapM_ (try @IOException . hClose) input
  pure Nothing

-- | Wait until the helper has cleaned up. Its code is not zero if it could not
-- remove the folder.
waitHelper :: Helper -> IO ExitCode
waitHelper helper = readMVar helper.ended

script :: String
script =
  unlines
    [ "trap '' HUP INT TERM QUIT",
      "folder=$1",
      "podman=",
      "groups=",
      "containers=",
      "",
      "# without VALUE LIST...: sets rest to the list without the value",
      "without() {",
      "  gone=$1",
      "  shift",
      "  rest=",
      "  for item; do",
      "    [ \"$item\" = \"$gone\" ] || rest=\"$rest $item\"",
      "  done",
      "}",
      "",
      "while read -r word value; do",
      "  case $word in",
      "    podman) podman=$value ;;",
      "    group) groups=\"$groups $value\" ;;",
      "    group-ended) without \"$value\" $groups; groups=$rest ;;",
      "    container) containers=\"$containers $value\" ;;",
      "    container-ended) without \"$value\" $containers; containers=$rest ;;",
      "  esac",
      "done",
      "",
      "for group in $groups; do",
      "  kill -9 -\"$group\"",
      "done",
      "if [ -n \"$containers\" ]; then",
      "  \"$podman\" --remote=false rm --force --ignore --time 0 $containers",
      "fi",
      "",
      "# A program that was just killed may still finish a write, a program may have",
      "# taken permissions away, and a file from a container may belong to another",
      "# user of it, which only Podman can remove.",
      "tries=0",
      "until rm -rf \"$folder\"; do",
      "  tries=$((tries + 1))",
      "  [ \"$tries\" -lt 50 ] || exit 1",
      "  chmod -R u+rwX \"$folder\"",
      "  [ -z \"$podman\" ] || [ \"$tries\" -ne 5 ] || \"$podman\" --remote=false unshare rm -rf \"$folder\"",
      "  sleep 0.1",
      "done"
    ]
