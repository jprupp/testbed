-- |
-- Portability: Linux
--
-- Internal, and may change in any release. How a program is found, or got with
-- Podman.
module Testbed.Internal.Fetch
  ( Program (..),
    Source (..),
    find,
    cacheKey,
    readCache,
    recordName,
  )
where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Exception (IOException, bracket, catch)
import Control.Monad (unless, void)
import Data.Bits (xor)
import Data.ByteString.Char8 qualified as C
import Data.Char (isHexDigit, ord)
import Data.List (dropWhileEnd, isPrefixOf, stripPrefix)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Word (Word64)
import Numeric (showHex)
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
import System.Posix.Files (getSymbolicLinkStatus, isRegularFile, isSymbolicLink, readSymbolicLink)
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

-- | Images already known to exist in Podman in this process.
pulled :: MVar (Set String)
pulled = unsafePerformIO (newMVar Set.empty)
{-# NOINLINE pulled #-}

-- | Mountpoint of 'nixVolume', once 'nixImage' and 'nixVolume' have been
-- checked in this process.
volumePath :: MVar (Maybe FilePath)
volumePath = unsafePerformIO (newMVar Nothing)
{-# NOINLINE volumePath #-}

-- | Get a command from a source with Podman. A t'ProgramError' says why not.
get :: Source -> String -> IO (String, Place)
get source command = case source of
  Nowhere -> failWith "there is nowhere to get it from"
  Nixpkgs package ->
    nix (cacheKey source command) command [] ["--impure", "--expr", packages <> "." <> package]
  NixFile file -> do
    path <- makeAbsolute file
    isFolder <- doesDirectoryExist path
    nix Nothing command [if isFolder then path else takeDirectory path] $
      ["--impure", "--expr", packages <> ".callPackage (/. + " <> nixString path <> ") {}"]
  Flake address
    | "." `isPrefixOf` address -> do
        let (relative, package) = break (== '#') address
        path <- dropTrailingPathSeparator <$> makeAbsolute relative
        nix Nothing command [path] ["--no-write-lock-file", "path:" <> path <> package]
    | otherwise ->
        nix (cacheKey source command) command [] ["--no-write-lock-file", address]
  Image image -> withWorkspaceOf maxBound $ \workspace -> do
    pull workspace image
    inImage workspace command image
  Containerfile file -> withWorkspaceOf maxBound $ \workspace -> do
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

-- | Make sure that Podman has an image, at most once per image in a process.
pull :: Workspace -> String -> IO ()
pull workspace image = do
  known <- modifyMVar pulled $ \seen -> pure (seen, Set.member image seen)
  unless known $ do
    void . capture workspace ("Podman could not get the image " <> image) $
      shell "podman --remote=false image exists \"$1\" || exec podman --remote=false pull \"$1\"" [image]
    modifyMVar pulled $ \seen -> pure (Set.insert image seen, ())

-- | Ensure 'nixImage' is present and 'nixVolume' is ready, at most once per
-- process, and return the mountpoint of 'nixVolume' if it can be read.
ensureNixReady :: IO (Maybe FilePath)
ensureNixReady = modifyMVar volumePath $ \case
  Just mount -> do
    stillThere <- doesDirectoryExist (mount </> "var")
    if stillThere
      then pure (Just mount, Just mount)
      else initNix
  Nothing -> initNix
  where
    initNix = withWorkspaceOf maxBound $ \workspace -> do
      pull workspace nixImage
      mount <- prepareVolume workspace
      pure (mount, mount)

-- | Build a package with Nix in a container, and find a command in it. It
-- needs the folders that the arguments name. For a pinned source whose path is
-- already recorded in 'nixVolume', returns that path without starting a
-- container.
nix :: Maybe [String] -> String -> [FilePath] -> [String] -> IO (String, Place)
nix keyM command folders arguments = do
  mount <- ensureNixReady
  found <- case keyM of
    Just key ->
      readCache mount key >>= \case
        Just path -> pure path
        Nothing -> bracket (retrying (leaseNamed ("nix-" <> recordName key))) release $ \_ ->
          readCache mount key >>= \case
            Just path -> pure path
            Nothing -> buildWithRetry (Just key)
    Nothing -> buildWithRetry Nothing
  pure (found, InContainer ["--volume=" <> nixVolume <> ":/nix:ro"] nixImage)
  where
    buildWithRetry key =
      buildOnce key `catch` \(_ :: ProgramError) -> buildOnce key
    buildOnce key = withWorkspaceOf maxBound $ \workspace ->
      trim
        <$> capture
          workspace
          "Nix in a container could not build it"
          (Command "/bin/sh" (["-c", nixBuild, command] <> arguments) (AsRoot (options key) nixImage))
    options keyM' =
      concat
        [ ["--volume=" <> nixVolume <> ":/nix"],
          -- what Nix knows of the packages is kept with them
          ["--env=XDG_CACHE_HOME=/nix/var/cache"],
          ["--env=NIX_CONFIG=" <> nixSettings],
          cacheEnv keyM',
          ["--volume=" <> path <> ":" <> path <> ":ro" | path <- folders]
        ]
    cacheEnv Nothing = []
    cacheEnv (Just key) =
      [ "--env=TESTBED_CACHE_FILE=" <> recordName key,
        "--env=TESTBED_CACHE_KEY=" <> unlines key
      ]

-- | The cache key of a pinned Nix source, or 'Nothing' for a source whose
-- result may change between runs (a local path, a recipe file, or a floating
-- flake reference).
cacheKey :: Source -> String -> Maybe [String]
cacheKey source command = case source of
  Nixpkgs package -> valid ["nixpkgs", packages, package, command]
  Flake address
    | "." `isPrefixOf` address -> Nothing
    | pinned (fst (break (== '#') address)) -> valid ["flake", address, command]
    | otherwise -> Nothing
  _ -> Nothing
  where
    valid key
      | all (notElem '\n') key = Just key
      | otherwise = Nothing

-- | Whether a flake reference (without its @#attribute@) names a fixed
-- revision: a 40-hex commit in a @github:@, @gitlab:@ or @sourcehut:@ path,
-- a 40-hex @rev=@ query parameter, or a @narHash=@ query parameter.
pinned :: String -> Bool
pinned ref = case break (== ':') ref of
  (scheme, ':' : rest) ->
    let (path, query) = break (== '?') rest
        parameters = [(k, drop 1 v) | (k, v) <- break (== '=') <$> splitOn '&' (drop 1 query)]
        inPath =
          scheme `elem` ["github", "gitlab", "sourcehut"] && case splitOn '/' path of
            [_, _, rev] -> isCommit rev
            _ -> False
     in inPath || any isCommit (lookupAll "rev" parameters) || not (null (lookupAll "narHash" parameters))
  _ -> False
  where
    isCommit rev = length rev == 40 && all isHexDigit rev
    lookupAll key = map snd . filter ((== key) . fst)
    splitOn c s = case break (== c) s of
      (part, _ : more) -> part : splitOn c more
      (part, []) -> [part]

-- | A deterministic 32-hex-digit file name for a cache key, from two 64-bit
-- FNV-1a hashes with distinct seeds. The full key is stored in the file and
-- checked on read, so a collision cannot match the wrong program.
recordName :: [String] -> String
recordName key = hex64 (fnv1a 14695981039346656037 bytes) <> hex64 (fnv1a 12638153115695167455 bytes)
  where
    bytes = unlines key
    fnv1a :: Word64 -> String -> Word64
    fnv1a !h [] = h
    fnv1a !h (c : cs) = fnv1a ((h `xor` fromIntegral (ord c)) * 1099511628211) cs
    hex64 :: Word64 -> String
    hex64 w =
      let s = showHex w ""
       in replicate (16 - length s) '0' <> s

-- | Look up a recorded Nix store path inside the volume mountpoint, and check
-- that its key matches and the binary exists in the volume.
readCache :: Maybe FilePath -> [String] -> IO (Maybe FilePath)
readCache Nothing _ = pure Nothing
readCache (Just mount) key = do
  let file = mount </> "var" </> "testbed-cache" </> recordName key
  content <- (Just <$> readFile file) `catch` \(_ :: IOException) -> pure Nothing
  case lines <$> content of
    Just (path : storedKey) | storedKey == key -> do
      there <- existsInVolume mount path
      pure (if there then Just path else Nothing)
    _ -> pure Nothing

-- | Whether a @\/nix\/...@ path refers to a regular file in the volume
-- mountpoint, following relative and @\/nix\/...@ symlinks without consulting
-- the host's @\/nix@.
existsInVolume :: FilePath -> FilePath -> IO Bool
existsInVolume mount = go (8 :: Int)
  where
    go 0 _ = pure False
    go n path = case stripPrefix "/nix/" (cleanPath path) of
      Nothing -> pure False
      Just rel ->
        let host = mount </> rel
         in ( do
                status <- getSymbolicLinkStatus host
                if isSymbolicLink status
                  then do
                    target <- readSymbolicLink host
                    let next =
                          if "/" `isPrefixOf` target
                            then target
                            else takeDirectory path </> target
                    go (n - 1) next
                  else pure (isRegularFile status)
            )
              `catch` \(_ :: IOException) -> pure False
    cleanPath p = "/" <> goParts [] (parts p)
    parts "" = []
    parts s = case break (== '/') s of
      ("", _ : rest) -> parts rest
      (part, _ : rest) -> part : parts rest
      (part, "") -> [part]
    goParts acc [] = concatMap (\x -> if null x then "" else x) (intersperseSlash (reverse acc))
    goParts acc ("." : rest) = goParts acc rest
    goParts (_ : acc) (".." : rest) = goParts acc rest
    goParts [] (".." : rest) = goParts [] rest
    goParts acc (seg : rest) = goParts (seg : acc) rest
    intersperseSlash [] = []
    intersperseSlash [x] = [x]
    intersperseSlash (x : xs) = x : "/" : intersperseSlash xs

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
    [ "docker.io/nixos/nix:2.36.1@sha256:",
      nixDigest
    ]

nixDigest :: String
nixDigest = "c6d705b3a31501522d4492c4c136d785618a593ea0f30a6be1cbf3e5d8e0fc90"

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
      "02a9f7a576edafdffba565cbfd9fabf5996e88f6.tar.gz\"; ",
      "sha256 = \"sha256-uL+VwtefSFGHFkQv2/jqwzHQB7WsnK2KZAVAA5dggV8=\"; }) {})"
    ]

-- | A package may have several outputs, of which one has the command, whose
-- name is @$0@. When @TESTBED_CACHE_FILE@ is set, records the resolved path
-- atomically in @\/nix\/var\/testbed-cache@.
nixBuild :: String
nixBuild =
  unlines
    [ "outputs=$(nix build --no-link --print-out-paths \"$@\") || exit",
      "for output in $outputs; do",
      "  if [ -x \"$output/bin/$0\" ]; then",
      "    found=\"$output/bin/$0\"",
      "    if [ -n \"${TESTBED_CACHE_FILE:-}\" ]; then",
      "      mkdir -p /nix/var/testbed-cache",
      "      chmod 755 /nix/var/testbed-cache",
      "      tmp=\"/nix/var/testbed-cache/${TESTBED_CACHE_FILE}.$$\"",
      "      printf '%s\\n%s' \"$found\" \"$TESTBED_CACHE_KEY\" > \"$tmp\"",
      "      chmod 644 \"$tmp\"",
      "      mv -f \"$tmp\" \"/nix/var/testbed-cache/${TESTBED_CACHE_FILE}\"",
      "    fi",
      "    echo \"$found\"",
      "    exit",
      "  fi",
      "done",
      "echo \"There is no bin/$0 in\" $outputs >&2",
      "exit 1"
    ]

-- | Make the volume of Nix, once on a computer, with what the image has in
-- @\/nix@. The folder @var@ comes last, in one step: if it is there, all is.
-- Returns the host mountpoint of the volume if it can be read.
prepareVolume :: Workspace -> IO (Maybe FilePath)
prepareVolume workspace = do
  ready <- findReady
  case ready of
    Just mount -> pure (Just mount)
    Nothing -> bracket (retrying (leaseNamed nixVolume)) release $ \_ -> do
      -- another run of tests may have made it in the meantime
      readyNow <- findReady
      case readyNow of
        Just mount -> pure (Just mount)
        Nothing -> do
          void . capture workspace "Podman could not make a volume for Nix" $
            Command "/bin/sh" ["-c", copy] (AsRoot ["--volume=" <> nixVolume <> ":/new"] nixImage)
          findReady
  where
    findReady = do
      place <- trim . C.unpack <$> quiet
      if null place
        then pure Nothing
        else do
          hasVar <- doesDirectoryExist (place </> "var")
          pure (if hasVar then Just place else Nothing)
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
