{-# LANGUAGE OverloadedStrings #-}

-- |
-- Portability: Linux
--
-- Run the programs that a test needs: a database, a node, a command-line tool.
--
-- > {-# LANGUAGE OverloadedStrings #-}
-- >
-- > import Test.Hspec
-- > import Testbed
-- >
-- > valkey :: String -> Program
-- > valkey = nixpkgs "valkey"
-- >
-- > spec :: Spec
-- > spec = around withWorkspace $
-- >   it "stores a value" $ \w -> do
-- >     port <- freePort w
-- >     _ <- start w (valkey "valkey-server") ["--port", show port] (Prints "Ready to accept connections")
-- >     let cli args = run w (valkey "valkey-cli") (["-p", show port] <> args) ""
-- >     _ <- cli ["set", "colour", "blue"]
-- >     (_, answer, _) <- cli ["get", "colour"]
-- >     answer `shouldBe` "blue\n"
--
-- A program is found in this way:
--
-- 1. If its command is on the @PATH@, that one runs.
-- 2. If not, testbed gets it with Podman, and it runs in a container.
-- 3. If that cannot be done either, the test is skipped: Hspec shows it as
--    pending, with the reason.
--
-- Under Nix the package lists the program among the dependencies of its tests,
-- which puts it on the @PATH@. With @TESTBED_NO_SKIP=1@ in the environment, a
-- program that cannot be had fails the test.
module Testbed
  ( -- * Programs
    Program,
    command,
    nixpkgs,
    nixpkgsAt,
    flake,
    nixFile,
    image,
    containerfile,
    inVariable,

    -- * Workspaces
    Workspace,
    withWorkspace,
    folder,
    freePort,

    -- * A command that ends
    run,

    -- * A server
    Server,
    Ready (..),
    start,
    output,
    stop,
    kill,
    freeze,
    thaw,

    -- * Errors
    ProgramError (..),
  )
where

import Control.Concurrent.Async (race)
import Control.Exception
  ( SomeAsyncException (..),
    SomeException,
    displayException,
    fromException,
    onException,
    throwIO,
    try,
  )
import Control.Monad (when)
import Data.ByteString (ByteString)
import Data.IORef (newIORef, readIORef, writeIORef)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import Test.Hspec.Core.Spec (ResultStatus (..))
import Testbed.Internal.Fetch
import Testbed.Internal.System (retrying)
import Testbed.Internal.Workspace

-- | A command that must be there already, and that testbed never gets by
-- itself.
--
-- It is also for a program that your own project builds: with
-- @build-tool-depends: my-package:my-server@, Stack, Cabal and Nix all put it on
-- the @PATH@ of the tests.
command :: String -> Program
command name = Program {command = name, variable = Nothing, source = Nowhere}

-- | A package of nixpkgs, and a command that it has:
-- @nixpkgs "valkey" "valkey-server"@. Each release of testbed has one version of
-- nixpkgs; 'nixpkgsAt' takes another.
nixpkgs :: String -> String -> Program
nixpkgs package name = (command name) {source = Nixpkgs package}

-- | A package of the nixpkgs that you name, and a command that it has:
-- @nixpkgsAt "nixos-26.11" "valkey" "valkey-server"@. The first word is a
-- branch, a tag or a commit of @github:NixOS\/nixpkgs@. With a branch, the
-- program changes when the branch does.
nixpkgsAt :: String -> String -> String -> Program
nixpkgsAt version package = flake ("github:NixOS/nixpkgs/" <> version <> "#" <> package)

-- | A package of a flake, as Nix writes it, and a command that it has:
-- @flake "github:OWNER\/REPO\/COMMIT#my-server" "my-server"@. Name a commit, so
-- that the program does not change by itself.
--
-- An address that starts with a dot is a folder of your package:
-- @flake ".\/nix\/tools#my-tool" "my-tool"@. Nix copies the whole folder when
-- something in it changes, so give the flake a small folder of its own.
--
-- If the flake names a binary cache, it is used. To name a flake is to trust its
-- caches as well as what it builds.
flake :: String -> String -> Program
flake address name = (command name) {source = Flake address}

-- | A Nix recipe of your own, in the form that nixpkgs uses for its packages
-- (@{ stdenv, fetchurl, ... }: ...@), and a command of what it builds. The path
-- is relative to your package. The recipe sees the files of its own folder.
--
-- What it asks for comes from the nixpkgs that 'nixpkgs' uses. A recipe that
-- asks for nothing (@{ }: ...@) can import a nixpkgs of its own.
nixFile :: FilePath -> String -> Program
nixFile file name = (command name) {source = NixFile file}

-- | An image of a registry, and a command in it:
-- @image "docker.io\/library\/postgres:17-alpine" "initdb"@. The command takes the
-- place of what the image runs by itself, so any set-up that it does is left out.
image :: String -> String -> Program
image name program = (command program) {source = Image name}

-- | A recipe for an image, and a command in it. The path is relative to your
-- package. The recipe sees the files of its own folder.
containerfile :: FilePath -> String -> Program
containerfile file name = (command name) {source = Containerfile file}

-- | Look at an environment variable, which holds the path of the executable, and
-- not at the @PATH@. It is for two programs of the same name, or for a version
-- that matters:
--
-- > inVariable "MY_POSTGRES" (nixpkgs "postgresql_17" "postgres")
--
-- If the variable is not set, testbed gets the program with Podman. If it is set
-- and there is no such program, the test is skipped: another program in its
-- place would be a surprise.
inVariable :: String -> Program -> Program
inVariable name program = program {variable = Just name}

-- | Do something with a new workspace: an empty folder, and the servers started
-- in it. In the end the servers are killed and the folder is removed, even if
-- the tests are killed with @kill -9@.
--
-- If the action throws an exception, the last lines of each server go to the
-- errors of the tests.
withWorkspace :: (Workspace -> IO a) -> IO a
withWorkspace = withWorkspaceOf (5 * 60 * 1000000)

-- | The folder of a workspace, and the working directory of its programs. Its
-- path is short, so that a Unix socket fits in it. It is the only folder that a
-- program sees in a container.
folder :: Workspace -> FilePath
folder workspace = workspace.folder

-- | Run a command, with an input, until it ends: its exit code, output and
-- errors. A command that has not ended after five minutes is a t'ProgramError'.
--
-- The code of a command that a signal ended is 128 and the number of the signal,
-- as in a shell.
run :: Workspace -> Program -> [String] -> ByteString -> IO (ExitCode, ByteString, ByteString)
run workspace program arguments input = do
  what <- obtain program arguments
  process <- launch workspace what Apart input
  code <- within workspace.limit (tooLong process) (waitProcess process) `onException` killProcess process
  out <- printed process
  err <- errors process
  byPodman <- podmanFailed process code
  when byPodman . failWith $ "Podman could not run " <> program.command <> ": " <> readable err
  pure (code, out, err)
  where
    tooLong process = do
      out <- printed process
      err <- errors process
      failWith (program.command <> " has not ended in time. Its last lines:\n" <> lastLines (out <> err))

-- | A program that runs beside the test.
newtype Server = Server Process

-- | How a test knows that a server is ready.
data Ready
  = -- | It has printed this text, on either of its outputs.
    Prints String
  | -- | This action no longer throws an exception. It is tried again until then,
    -- more slowly each time. An action that uses 'run' must look at the exit code
    -- itself.
    Answers (IO ())

-- | Start a server and wait until it is ready. The server must stay in the
-- foreground.
--
-- It is a t'ProgramError', with what the server printed, if the server ends before
-- it is ready, or is not ready after five minutes.
start :: Workspace -> Program -> [String] -> Ready -> IO Server
start workspace program arguments ready = do
  what <- obtain program arguments
  process <- launch workspace what Together ""
  trouble <- newIORef ""
  let isReady = case ready of
        Prints text -> waitForText process text
        Answers action -> retrying $ do
          result <- try action
          case result of
            Right () -> pure (Just ())
            Left e
              | isFinal e -> throwIO e
              | otherwise -> Nothing <$ writeIORef trouble ("The last trouble: " <> displayException e <> "\n")
      failed how = do
        text <- printed process
        why <- readIORef trouble
        failWith (program.command <> " " <> how <> "\n" <> why <> "Its last lines:\n" <> lastLines text)
  flip onException (killProcess process) $
    within workspace.limit (failed "is not ready after a long time.") (race (waitProcess process) isReady) >>= \case
      Left code -> failed ("ended before it was ready, with " <> show code <> ".")
      Right () -> pure ()
  addServer workspace process
  pure (Server process)
  where
    -- a skipped or interrupted test, which no other try can change
    isFinal :: SomeException -> Bool
    isFinal e = case (fromException e, fromException e) of
      (Just (SomeAsyncException _), _) -> True
      (_, Just Pending {}) -> True
      _ -> False

-- | Find or get a program. If it cannot be had, the test is skipped, which Hspec
-- does with an exception of its own.
obtain :: Program -> [String] -> IO Command
obtain program arguments =
  find program >>= \case
    Right (executable, place) -> pure Command {executable, arguments, place}
    Left reason -> do
      let text = program.command <> " cannot be had: " <> reason
      required <- lookupEnv "TESTBED_NO_SKIP"
      if maybe True null required then throwIO (Pending Nothing (Just text)) else failWith text

-- | All that a server has printed so far, errors included.
output :: Server -> IO ByteString
output (Server process) = printed process

-- | Ask a server to end, with SIGTERM, and wait until it has. It gives the exit
-- code, also of a server that has ended already.
stop :: Server -> IO ExitCode
stop (Server process) = stopProcess process

-- | Force a server to end, with SIGKILL, and wait until it has.
kill :: Server -> IO ()
kill (Server process) = killProcess process

-- | Halt a server, with its connections left open, until 'thaw'.
freeze :: Server -> IO ()
freeze (Server process) = freezeProcess process

-- | Let a server go on after 'freeze'.
thaw :: Server -> IO ()
thaw (Server process) = thawProcess process
