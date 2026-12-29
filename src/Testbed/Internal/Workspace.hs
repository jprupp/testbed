-- |
-- Portability: Linux
--
-- Internal, and may change in any release. A workspace, and the processes that
-- run in it.
module Testbed.Internal.Workspace
  ( -- * Workspaces
    Workspace (folder, limit),
    withWorkspaceOf,
    freePort,
    addServer,
    newContainer,

    -- * Processes
    Command (..),
    Place (..),
    Output (..),
    Process,
    launch,
    waitProcess,
    waitForText,
    printed,
    errors,
    lastLines,
    readable,
    podmanFailed,
    within,

    -- * Signals
    stopProcess,
    killProcess,
    freezeProcess,
    thawProcess,

    -- * Errors
    ProgramError (..),
    failWith,
    podmanEnvironment,
  )
where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar
  ( MVar,
    modifyMVar,
    modifyMVar_,
    newEmptyMVar,
    newMVar,
    putMVar,
    readMVar,
    swapMVar,
  )
import Control.Exception
  ( Exception (..),
    IOException,
    SomeAsyncException (..),
    SomeException,
    catch,
    mask,
    mask_,
    onException,
    throwIO,
    try,
  )
import Control.Monad (unless, void, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import System.Directory (doesFileExist, findExecutable, removeDirectoryRecursive)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeFileName, (</>))
import System.IO
  ( IOMode (ReadMode, WriteMode),
    SeekMode (AbsoluteSeek),
    hClose,
    hFlush,
    hPutStr,
    hSeek,
    openBinaryFile,
    stderr,
    withBinaryFile,
  )
import System.Posix.Directory (createDirectory)
import System.Posix.Signals (sigCONT, sigSTOP, sigTERM)
import System.Posix.Temp (mkdtemp)
import System.Posix.Types (ProcessID)
import System.Posix.User (getEffectiveGroupID, getEffectiveUserID)
import System.Process
  ( CreateProcess (..),
    StdStream (..),
    createProcess,
    getPid,
    proc,
    readCreateProcessWithExitCode,
    waitForProcess,
  )
import System.Timeout (timeout)
import Test.Hspec.Core.Spec (ResultStatus (..))
import Testbed.Internal.Helper
import Testbed.Internal.Ports (Lease, leasePort, release)
import Testbed.Internal.System

-- | Something that a test did with a program failed: the program was never
-- ready, or did not end in time.
newtype ProgramError = ProgramError String
  deriving (Eq, Show)

instance Exception ProgramError where
  displayException (ProgramError text) = text

failWith :: String -> IO a
failWith = throwIO . ProgramError

-- | An empty folder, and the programs that run in it. It ends with
-- 'Testbed.withWorkspace'.
data Workspace = Workspace
  { -- | The folder. It has a short path, so that a Unix socket fits in it.
    folder :: FilePath,
    -- | what testbed itself writes, apart from the files of the test
    private :: FilePath,
    helper :: Helper,
    leases :: MVar [Lease],
    count :: IORef Int,
    -- | the last first
    servers :: MVar [Process],
    -- | for a server to be ready, or a program to end, in microseconds
    limit :: Int
  }

-- | Run an action with a new workspace, given its limit in microseconds.
withWorkspaceOf :: Int -> (Workspace -> IO a) -> IO a
withWorkspaceOf limit action = do
  parent <- maybe "/tmp" (\t -> if null t then "/tmp" else t) <$> lookupEnv "TMPDIR"
  mask $ \restore -> do
    private <- mkdtemp (parent </> "testbed-")
    environment <- podmanEnvironment
    let folder = private </> "w"
    helper <- startHelper private environment `onException` removeDirectoryRecursive private
    leases <- newMVar []
    let end = do
          closeHelper helper
          code <- waitHelper helper `onException` freePorts
          freePorts
          pure code
        freePorts = mapM_ release =<< swapMVar leases []
        body = do
          createDirectory folder 0o700
          count <- newIORef 0
          servers <- newMVar []
          action Workspace {folder, private, helper, leases, count, servers, limit}
            `catch` \e -> do
              when (isFailure e) $ mapM_ report . reverse =<< readMVar servers
              throwIO e
    result <- restore body `onException` end
    code <- end
    unless (code == ExitSuccess) . failWith $ "testbed could not remove the folder " <> private
    pure result

-- | A TCP port that is free, on every address of the computer. No other
-- workspace of any test run gets it until this one ends.
freePort :: Workspace -> IO Int
freePort workspace = modifyMVar workspace.leases $ \leases -> do
  (port, lease) <- leasePort
  pure (lease : leases, port)

-- | Show the last lines of this program if the test fails.
addServer :: Workspace -> Process -> IO ()
addServer workspace server = modifyMVar_ workspace.servers (pure . (server :))

-- | A name for a container that the end of the workspace removes.
newContainer :: Workspace -> IO String
newContainer workspace = do
  index <- newIndex workspace
  let name = containerName workspace index
  void $ findPodman workspace
  known <- tell workspace.helper (Container name)
  unless known $ failWith "testbed: the workspace has ended"
  pure name

newIndex :: Workspace -> IO Int
newIndex workspace = atomicModifyIORef' workspace.count (\n -> (n + 1, n))

containerName :: Workspace -> Int -> String
containerName workspace index = takeFileName workspace.private <> "-" <> show index

-- | Podman, of which the helper then knows too.
findPodman :: Workspace -> IO FilePath
findPodman workspace = do
  podman <- maybe (failWith "testbed: there is no Podman") pure =<< findExecutable "podman"
  podman <$ tell workspace.helper (Podman podman)

-- | Whether an exception is the failure of a test, and not a test that is
-- skipped or interrupted.
isFailure :: SomeException -> Bool
isFailure e = case fromException e of
  Just Pending {} -> False
  _ -> case fromException e of
    Just (SomeAsyncException _) -> False
    Nothing -> True

report :: Process -> IO ()
report server = do
  text <- lastLines <$> printed server
  hPutStr stderr ("testbed: the last lines of " <> server.title <> ":\n" <> text)
  hFlush stderr

-- | An executable with its arguments.
data Command = Command
  { executable :: FilePath,
    arguments :: [String],
    place :: Place
  }

data Place
  = -- | an ordinary process
    Here
  | -- | an ordinary process that calls Podman, which keeps its images in the
    -- home of the user
    ForPodman
  | -- | A container, with the options that say what it sees, and an image. The
    -- program has the user's own id, and the folder of the workspace.
    InContainer [String] String
  | -- | A container like that, whose program is root in it and does not see the
    -- workspace.
    AsRoot [String] String

-- | Where the output of a program goes.
data Output
  = -- | both outputs into one file
    Together
  | -- | each into its own
    Apart
  | -- | the errors to those of the tests, so that somebody sees them at once
    ErrorsShown

-- | A program that was started.
data Process = Process
  { phase :: MVar Phase,
    ended :: MVar ExitCode,
    number :: ProcessID,
    -- | the name of its container
    container :: Maybe String,
    -- | what runs, for errors
    title :: String,
    -- | the start of the names of its files
    files :: FilePath,
    patience :: Int
  }

data Phase
  = Running
  | Frozen
  | -- | nobody may signal it any more
    Over
  deriving (Eq)

-- | Start a program, with an input.
launch :: Workspace -> Command -> Output -> ByteString -> IO Process
launch workspace command output input = do
  index <- newIndex workspace
  let files = workspace.private </> show index
      name = containerName workspace index
      container = case command.place of
        InContainer _ _ -> Just name
        AsRoot _ _ -> Just name
        _ -> Nothing
  inputFile <- if B.null input then pure "/dev/null" else (files <> ".in") <$ B.writeFile (files <> ".in") input
  (program, environment) <- case command.place of
    Here -> do
      own <- getEnvironment
      pure (command, ("HOME", workspace.folder) : filter ((/= "HOME") . fst) own)
    ForPodman -> (,) command <$> podmanEnvironment
    InContainer options image -> do
      user <- getEffectiveUserID
      group <- getEffectiveGroupID
      let -- root needs no mapping, and Podman has none for it
          identity = if user == 0 then [] else ["--userns=keep-id", "--user", show user <> ":" <> show group]
          files' = ["--volume", workspace.folder <> ":" <> workspace.folder, "--workdir", workspace.folder]
      inPodman name (identity <> files' <> ["--env", "HOME=" <> workspace.folder] <> options) image files
    AsRoot options image -> inPodman name options image files
  mask_ $ do
    out <- openBinaryFile (files <> ".out") WriteMode
    err <- case output of
      Together -> pure (UseHandle out)
      Apart -> UseHandle <$> openBinaryFile (files <> ".err") WriteMode
      ErrorsShown -> pure Inherit
    (gate, _, _, process) <-
      createProcess
        (proc "/bin/sh" (["-c", gated, program.executable, inputFile] <> program.arguments))
          { std_in = CreatePipe,
            std_out = UseHandle out,
            std_err = err,
            cwd = Just workspace.folder,
            env = Just environment,
            create_group = True
          }
    -- there is a number until somebody waits for the process
    number <- maybe (failWith "testbed: a new process has no number") pure =<< getPid process
    phase <- newMVar Running
    ended <- newEmptyMVar
    let title = case command.place of
          Here -> command.executable
          ForPodman -> command.executable
          InContainer _ image -> command.executable <> " of " <> image
          AsRoot _ image -> command.executable <> " of " <> image
        patience = workspace.limit
        this = Process {phase, ended, number, container, title, files, patience}
        open = do
          -- a program that somebody killed already does not read this
          mapM_ (\h -> hPutStr h "\n") gate `orIgnore` ()
          mapM_ hClose gate `orIgnore` ()
        shut = mapM_ hClose gate `orIgnore` ()
    known <- tell workspace.helper (Group number)
    mapM_ (tell workspace.helper . Container) container
    -- not before: it may tell the helper to forget the group
    void . forkIO $ watch workspace.helper this (waitForProcess process)
    if known
      then this <$ open
      else shut >> failWith ("testbed: the workspace has ended, so " <> title <> " cannot run in it")
  where
    orIgnore action value = either (\e -> const value (e :: IOException)) id <$> try action
    inPodman name options image files = do
      podman <- findPodman workspace
      environment <- podmanEnvironment
      let always =
            [ "--remote=false",
              "run",
              "--rm",
              "--init",
              "--interactive",
              "--name=" <> name,
              "--label=testbed",
              "--pull=never",
              "--log-driver=none",
              "--network=host",
              "--security-opt=label=disable",
              "--pidfile=" <> files <> ".pid",
              "--entrypoint=" <> command.executable
            ]
      pure (Command podman (always <> options <> [image] <> command.arguments) Here, environment)

-- | It waits for a line before it becomes the program, so that the helper knows
-- of the program before it runs. If the tests die first, there is no line.
gated :: String
gated = "read -r go || exit; input=$1; shift; exec \"$0\" \"$@\" <\"$input\""

-- | Note the end of a program, whatever ends it.
watch :: Helper -> Process -> IO ExitCode -> IO ()
watch helper process reap = do
  whenEnded process.number
  code <- modifyMVar process.phase $ \_ -> do
    -- its children, and those of them that it left behind
    killGroup process.number
    known <- tell helper (GroupEnded process.number)
    -- a helper that cleans up may signal the group until it has ended
    unless known . void $ waitHelper helper
    code <- reap
    pure (Over, code)
  case (process.container, code) of
    -- somebody killed Podman, so the container may still run: it stays known
    (Just _, ExitFailure n) | n < 0 -> pure ()
    (Just name, _) -> void $ tell helper (ContainerEnded name)
    (Nothing, _) -> pure ()
  putMVar process.ended $ case code of
    ExitFailure n | n < 0 -> ExitFailure (128 - n) -- as a shell gives it
    _ -> code

-- | Wait until a program has printed a text.
waitForText :: Process -> String -> IO ()
waitForText process text = do
  -- how much was read, and the end of it, which may be the start of the text
  progress <- newIORef (0, B.empty)
  retrying $ do
    (size, end) <- readIORef progress
    new <- withBinaryFile (process.files <> ".out") ReadMode $ \h -> do
      hSeek h AbsoluteSeek size
      B.hGetContents h
    let seen = end <> new
    writeIORef progress (size + fromIntegral (B.length new), B.takeEnd (B.length wanted - 1) seen)
    pure (if wanted `B.isInfixOf` seen then Just () else Nothing)
  where
    wanted = encodeUtf8 (T.pack text)

-- | The end of an output, for an error.
lastLines :: ByteString -> String
lastLines text = unlines (map ("  " <>) (drop (length ls - 30) ls))
  where
    ls = lines (readable text)

readable :: ByteString -> String
readable = T.unpack . decodeUtf8With lenientDecode

waitProcess :: Process -> IO ExitCode
waitProcess process = readMVar process.ended

-- | All that a program has printed so far.
printed :: Process -> IO ByteString
printed process = B.readFile (process.files <> ".out")

-- | All its errors so far, if they are 'Apart'.
errors :: Process -> IO ByteString
errors process = B.readFile (process.files <> ".err")

-- | Whether it was Podman that failed, and not the program in the container,
-- which may use the same code.
podmanFailed :: Process -> ExitCode -> IO Bool
podmanFailed process code = case process.container of
  Just _ | code == ExitFailure 125 -> not <$> doesFileExist (process.files <> ".pid")
  _ -> pure False

-- | Do something within the limit of the workspace, or give up in this way.
within :: Int -> IO a -> IO a -> IO a
within patience giveUp action = timeout patience action >>= maybe giveUp pure

-- | Ask a program to end, and wait for it.
stopProcess :: Process -> IO ExitCode
stopProcess process = do
  problem <- withPhase process $ \case
    Over -> pure (Over, "")
    phase -> do
      when (phase == Frozen) . void $ resume process
      problem <- signal process ["kill", "--signal=TERM"] (signalLeader sigTERM)
      pure (Running, problem)
  awaitEnd process "was asked to stop, and" problem

-- | Force a program to end, and wait for it.
killProcess :: Process -> IO ()
killProcess process = do
  problem <- withPhase process $ \case
    Over -> pure (Over, "")
    phase -> do
      when (phase == Frozen) . void $ resume process
      problem <- signal process ["kill"] killGroup
      -- a container that Podman has not made yet, or that has just ended
      unless (null problem) $ do
        killGroup process.number
        void $ signal process ["rm", "--force", "--ignore", "--time=0"] (const (pure ()))
      pure (Running, problem)
  void $ awaitEnd process "was killed, and" problem

awaitEnd :: Process -> String -> String -> IO ExitCode
awaitEnd process what problem =
  within process.patience giveUp (waitProcess process)
  where
    giveUp = failWith (unwords [process.title, what, "has not ended in time."] <> problem)

-- | Halt a program, with its children, until 'thawProcess'.
freezeProcess :: Process -> IO ()
freezeProcess process = withPhase process $ \case
  Over -> failWith (process.title <> " cannot be frozen: it has ended")
  Frozen -> pure (Frozen, ())
  Running -> do
    must process =<< signal process ["pause"] (\group -> signalGroup sigSTOP group >> whenStopped group)
    pure (Frozen, ())

thawProcess :: Process -> IO ()
thawProcess process = withPhase process $ \case
  Over -> failWith (process.title <> " cannot be thawed: it has ended")
  Running -> pure (Running, ())
  Frozen -> (Running, ()) <$ (must process =<< resume process)

withPhase :: Process -> (Phase -> IO (Phase, a)) -> IO a
withPhase process = modifyMVar process.phase

resume :: Process -> IO String
resume process = signal process ["unpause"] (signalGroup sigCONT)

must :: Process -> String -> IO ()
must process problem = unless (null problem) . failWith $ process.title <> ": " <> problem

-- | Signal the container of a program with a command of Podman, or its group of
-- processes. It gives what Podman says if it fails, as it does for a container
-- that has just ended.
signal :: Process -> [String] -> (ProcessID -> IO ()) -> IO String
signal process command direct = case process.container of
  Nothing -> "" <$ direct process.number
  Just name -> do
    environment <- podmanEnvironment
    (code, _, problem) <-
      readCreateProcessWithExitCode
        (proc "podman" ("--remote=false" : command <> [name])) {env = Just environment}
        ""
    pure (if code == ExitSuccess then "" else " Podman says: " <> problem)

-- | The environment of the tests, without what sends Podman to another
-- computer, which cannot see the folder of the workspace.
podmanEnvironment :: IO [(String, String)]
podmanEnvironment = filter ((`notElem` ["CONTAINER_HOST", "CONTAINER_CONNECTION"]) . fst) <$> getEnvironment
