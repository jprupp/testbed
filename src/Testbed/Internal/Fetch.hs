-- |
-- Portability: Linux
--
-- Internal, and may change in any release. How a program is found, or got with
-- Podman.
module Testbed.Internal.Fetch
  ( Program (..),
    Source (..),
    find,
  )
where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Exception (IOException, bracket, catch)
import Control.Monad (unless, void)
import Data.ByteString.Char8 qualified as C
import Data.List (dropWhileEnd, isPrefixOf)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import System.Directory
  ( doesDirectoryExist,
    doesFileExist,
    executable,
    findExecutable,
    getPermissions,
    makeAbsolute,
  )
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (dropTrailingPathSeparator, takeDirectory, (</>))
import System.IO.Unsafe (unsafePerformIO)
import Testbed.Internal.Ports (leaseNamed, release)
import Testbed.Internal.System (retrying)
import Testbed.Internal.Workspace

-- | A program that a test needs: a command, and where it comes from.
data Program = Program
  { command :: String,
    -- | the environment variable to look at instead of the @PATH@
    variable :: Maybe String,
    source :: Source
  }
  deriving (Eq, Ord, Show)

-- | Where a program comes from if this computer does not have it.
data Source
  = Nowhere
  | Nixpkgs String
  | Flake String
  | NixFile FilePath
  | Image String
  | Containerfile FilePath
  deriving (Eq, Ord, Show)

-- | Where a program is, or why it cannot be had.
find :: Program -> IO (Either String (String, Place))
find program = do
  looked <- look program
  case looked of
    Found path -> pure (Right (path, Here))
    Wrong reason -> pure (Left reason)
    Missing reason -> case program.source of
      Nowhere -> pure (Left reason)
      source ->
        findExecutable "podman" >>= \case
          Nothing -> pure (Left (reason <> ", and there is no Podman"))
          Just _ -> either (Left . ((reason <> ", and ") <>)) Right <$> once source program.command

data Looked
  = Found FilePath
  | Missing String
  | -- | the user named a file that is no program: another would be a surprise
    Wrong String

look :: Program -> IO Looked
look program = case program.variable of
  Nothing -> maybe (pure (Missing "not on the PATH")) (fmap Found . makeAbsolute) =<< findExecutable program.command
  Just variable ->
    lookupEnv variable >>= \case
      Just path | not (null path) -> do
        usable <- (&&) <$> doesFileExist path <*> (executable <$> getPermissions path) `catch` none
        if usable
          then Found <$> makeAbsolute path
          else pure (Wrong (variable <> " names " <> path <> ", which is not a program"))
      _ -> pure (Missing (variable <> " is not set"))
  where
    none :: IOException -> IO Bool
    none _ = pure False

type Slot = MVar (Maybe (Either String (String, Place)))

-- | What was got in this run of the tests, or failed to be.
slots :: MVar (Map (Source, String) Slot)
slots = unsafePerformIO (newMVar Map.empty)
{-# NOINLINE slots #-}

-- | Get a command from a source, once in a run of the tests. If that is
-- interrupted, the next that needs it tries again.
once :: Source -> String -> IO (Either String (String, Place))
once source command = do
  slot <- modifyMVar slots $ \known -> case Map.lookup (source, command) known of
    Just slot -> pure (known, slot)
    Nothing -> do
      slot <- newMVar Nothing
      pure (Map.insert (source, command) slot known, slot)
  modifyMVar slot $ \case
    Just result -> pure (Just result, result)
    Nothing -> do
      result <- (Right <$> get source command) `catch` (pure . Left . text) `catch` (pure . Left . problem)
      pure (Just result, result)
  where
    text (ProgramError reason) = reason
    problem :: IOException -> String
    problem = show

-- | Get a command from a source with Podman. A t'ProgramError' says why not.
get :: Source -> String -> IO (String, Place)
get source command = withWorkspaceOf maxBound $ \workspace -> case source of
  Nowhere -> failWith "there is nowhere to get it from"
  Nixpkgs package -> nix workspace command [] ["--impure", "--expr", packages <> "." <> package]
  NixFile file -> do
    path <- makeAbsolute file
    isFolder <- doesDirectoryExist path
    nix workspace command [if isFolder then path else takeDirectory path] $
      ["--impure", "--expr", packages <> ".callPackage (/. + " <> nixString path <> ") {}"]
  Flake address
    | "." `isPrefixOf` address -> do
        let (relative, package) = break (== '#') address
        path <- dropTrailingPathSeparator <$> makeAbsolute relative
        nix workspace command [path] ["--no-write-lock-file", "path:" <> path <> package]
    | otherwise -> nix workspace command [] ["--no-write-lock-file", address]
  Image image -> do
    pull workspace image
    inImage workspace command image
  Containerfile file -> do
    path <- makeAbsolute file
    let result = workspace.folder </> "image"
    void . capture workspace "Podman could not build its image" $
      -- the steps of the build go where its errors go
      shell
        "exec podman --remote=false build --iidfile \"$1\" --file \"$2\" \"$3\" >&2"
        [result, path, takeDirectory path]
    inImage workspace command =<< readFile result

-- | A command of an image, if the image has it. Podman finds that out when it
-- sets up a container, without running anything.
inImage :: Workspace -> String -> String -> IO (String, Place)
inImage workspace command image = do
  name <- newContainer workspace
  void . capture workspace ("its image has no " <> command) $
    shell
      ( unwords
          [ "podman --remote=false create --quiet --name \"$1\" --network=none --log-driver=none",
            "--entrypoint \"$2\" \"$3\" && podman --remote=false init \"$1\""
          ]
      )
      [name, command, image]
  pure (command, InContainer [] image)

-- | Make sure that Podman has an image.
pull :: Workspace -> String -> IO ()
pull workspace image =
  void . capture workspace ("Podman could not get the image " <> image) $
    shell "podman --remote=false image exists \"$1\" || exec podman --remote=false pull \"$1\"" [image]

-- | Build a package with Nix in a container, and find a command in it. It
-- needs the folders that the arguments name.
nix :: Workspace -> String -> [FilePath] -> [String] -> IO (String, Place)
nix workspace command folders arguments = do
  pull workspace nixImage
  prepareVolume workspace
  found <-
    capture workspace "Nix in a container could not build it" $
      Command "/bin/sh" (["-c", nixBuild, command] <> arguments) (AsRoot options nixImage)
  pure (trim found, InContainer ["--volume=" <> nixVolume <> ":/nix:ro"] nixImage)
  where
    options =
      concat
        [ ["--volume=" <> nixVolume <> ":/nix"],
          -- what Nix knows of the packages is kept with them
          ["--env=XDG_CACHE_HOME=/nix/var/cache"],
          ["--env=NIX_CONFIG=" <> nixSettings],
          ["--volume=" <> path <> ":" <> path <> ":ro" | path <- folders]
        ]

-- | A script that calls Podman.
shell :: String -> [String] -> Command
shell script arguments = Command "/bin/sh" (["-c", script, "testbed"] <> arguments) ForPodman

-- | What a command prints. Its errors, and so its progress, are shown at once.
-- If it fails, that is why the program cannot be had.
capture :: Workspace -> String -> Command -> IO String
capture workspace reason command = do
  process <- launch workspace command ErrorsShown mempty
  waitProcess process >>= \case
    ExitSuccess -> C.unpack <$> printed process
    _ -> failWith (reason <> " (see its output above)")

-- | The Nix that builds the programs. A new one starts a new volume.
nixImage :: String
nixImage =
  concat
    [ "docker.io/nixos/nix:2.36.0@sha256:",
      nixDigest
    ]

nixDigest :: String
nixDigest = "746280551ddc1c72177d1a597c05eacac86dfaa18d5d649bf86411278bcd5470"

-- | Where Nix in a container keeps its files, for all projects of the user.
nixVolume :: String
nixVolume = "testbed-nix-" <> take 12 nixDigest

nixSettings :: String
nixSettings =
  unlines
    [ -- first, since the next one is a setting of flakes
      "experimental-features = nix-command flakes",
      -- the caches that a flake names
      "accept-flake-config = true",
      "fallback = true",
      "max-jobs = auto"
    ]

-- | The packages of nixpkgs, at the version of this release of testbed.
packages :: String
packages =
  concat
    [ "(import (fetchTarball { url = \"https://github.com/NixOS/nixpkgs/archive/",
      "6aa7b2cef3e53e8098d6f01a7dc8f54b350f4957.tar.gz\"; ",
      "sha256 = \"sha256-HyxoX4B6qSi9OVwY6Pu7vbnonVWqjkEUvfUGelIZ3W8=\"; }) {})"
    ]

-- | A package may have several outputs, of which one has the command, whose
-- name is @$0@.
nixBuild :: String
nixBuild =
  unlines
    [ "outputs=$(nix build --no-link --print-out-paths \"$@\") || exit",
      "for output in $outputs; do",
      "  if [ -x \"$output/bin/$0\" ]; then",
      "    echo \"$output/bin/$0\"",
      "    exit",
      "  fi",
      "done",
      "echo \"There is no bin/$0 in\" $outputs >&2",
      "exit 1"
    ]

-- | Make the volume of Nix, once on a computer, with what the image has in
-- @\/nix@. The folder @var@ comes last, in one step: if it is there, all is.
prepareVolume :: Workspace -> IO ()
prepareVolume workspace = do
  ready <- isReady
  unless ready . bracket (retrying (leaseNamed nixVolume)) release $ \_ -> do
    -- another run of tests may have made it in the meantime
    readyNow <- isReady
    unless readyNow . void . capture workspace "Podman could not make a volume for Nix" $
      Command "/bin/sh" ["-c", copy] (AsRoot ["--volume=" <> nixVolume <> ":/new"] nixImage)
  where
    isReady = do
      place <- C.unpack <$> quiet
      if null place then pure False else doesDirectoryExist (trim place </> "var")
    -- nothing if there is no such volume
    quiet = do
      let inspect = "podman --remote=false volume inspect --format '{{.Mountpoint}}' \"$1\""
      process <- launch workspace (shell inspect [nixVolume]) Apart mempty
      waitProcess process >>= \case
        ExitSuccess -> printed process
        _ -> pure mempty
    copy =
      unlines
        [ "set -e",
          "[ ! -e /new/var ] || exit 0",
          "cp -a --remove-destination /nix/store /new/",
          "rm -rf /new/new-var",
          "cp -a /nix/var /new/new-var",
          "mv /new/new-var /new/var"
        ]

-- | Text as a string of the language of Nix.
nixString :: String -> String
nixString text = "\"" <> concatMap escape text <> "\""
  where
    escape c = if c `elem` "\\\"$" then ['\\', c] else [c]

trim :: String -> String
trim = dropWhileEnd (`elem` "\n ")
