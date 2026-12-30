{-# LANGUAGE OverloadedStrings #-}

module TestbedSpec (spec) where

import Control.Concurrent.Async (concurrently)
import Control.Exception (bracket, throwIO, try)
import Control.Monad (forM, forM_, replicateM, unless, void)
import Data.ByteString.Char8 qualified as C
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, nub)
import Network.Socket
import System.Directory
  ( createDirectory,
    createDirectoryIfMissing,
    doesPathExist,
    getPermissions,
    listDirectory,
    setOwnerWritable,
    setPermissions,
  )
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hClose)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files (createSymbolicLink, fileOwner, getFileStatus)
import System.Posix.Signals (sigKILL, signalProcess)
import System.Posix.User (getEffectiveUserID)
import System.Process (CreateProcess (..), StdStream (..), createProcess, getPid, proc, waitForProcess)
import Test.Hspec
import Test.Hspec.Core.Spec (ResultStatus (..))
import Testbed
import Testbed.Internal.Fetch (Source (..), cacheKey, readCache, recordName)
import Testbed.Internal.Ports (isFree, leaseNamed, leasePort, release)
import Testbed.Internal.System (retrying)
import Testbed.Internal.Workspace (withWorkspaceOf)
import Victim (withVictim)

spec :: Spec
spec = do
  describe "an ordinary program" $ do
    programs (command "sh")
    it "runs in the folder of the workspace, with the environment of the tests" $
      with "TESTBED_SPEC" (Just "here") . withWorkspace $ \w -> do
        (_, out, _) <- run w (command "sh") ["-c", "echo $PWD $HOME $TESTBED_SPEC"] ""
        C.words out `shouldBe` [C.pack (folder w), C.pack (folder w), "here"]
  describe "a program in a container" $ do
    programs (busybox "sh")
    it "is reached through the network of the computer" $ withWorkspace $ \w -> do
      port <- freePort w
      writeFile (folder w <> "/page") "hello\n"
      _ <- start w (busybox "httpd") ["-f", "-p", show port, "-h", folder w] (Answers (connectTo port))
      (_, out, _) <- run w (busybox "wget") ["-q", "-O", "-", "http://127.0.0.1:" <> show port <> "/page"] ""
      out `shouldBe` "hello\n"
  describe "sources" $ do
    forM_
      [ ("nixpkgs", nixpkgs "hello" "hello", ["--greeting=Good day"], "Good day\n"),
        ("nixpkgsAt", nixpkgsAt anotherNixpkgs "hello" "hello", ["--greeting=Good day"], "Good day\n"),
        ("flake", flake "./test/programs/flake#greeter" "greet", ["you"], "a flake greets you\n"),
        ("nixFile", nixFile "test/programs/recipe/package.nix" "greet", ["you"], "a recipe greets you\n"),
        ("containerfile", containerfile "test/programs/image/Containerfile" "greet", ["you"], "an image greets you\n")
      ]
      $ \(name, program, arguments, answer) ->
        it (name <> " gives a program") $ withWorkspace $ \w ->
          run w (absent program) arguments "" `shouldReturn` (ExitSuccess, answer, "")
    it "skip a test whose image has no such command, or cannot be had" $ withWorkspace $ \w -> do
      -- without Podman this test is skipped here
      _ <- run w (busybox "true") [] ""
      run w (busybox "no-such-command") [] "" `skips` "its image has no no-such-command"
      run w (absent (image "localhost/no-such-image:1" "sh")) [] "" `skips` "Podman could not get the image"
  describe "Nix volume cache" $ do
    it "caches nixpkgs and pinned flakes, and skips local or floating sources" $ do
      cacheKey (Nixpkgs "valkey") "valkey-server" `shouldSatisfy` (/= Nothing)
      cacheKey (Flake ("github:NixOS/nixpkgs/" <> anotherNixpkgs <> "#hello")) "hello" `shouldSatisfy` (/= Nothing)
      cacheKey (Flake ("git+https://example.com/repo?rev=" <> anotherNixpkgs <> "&submodules=1#p")) "p" `shouldSatisfy` (/= Nothing)
      cacheKey (Flake "https://example.com/a.tar.gz?narHash=sha256-abc=#p") "p" `shouldSatisfy` (/= Nothing)
      cacheKey (Flake "github:NixOS/nixpkgs/nixos-26.11#hello") "hello" `shouldBe` Nothing
      cacheKey (Flake "./test/programs/flake#greeter") "greet" `shouldBe` Nothing
      cacheKey (NixFile "test/programs/recipe/package.nix") "greet" `shouldBe` Nothing
      cacheKey (Image "busybox:latest") "sh" `shouldBe` Nothing
    it "reads a recorded path when the key and binary match, including symlinks inside /nix" $ withWorkspace $ \w -> do
      let mount = folder w
          key = ["nixpkgs", "pkgs", "hello", "hello"]
          cacheFile = mount </> "var" </> "testbed-cache" </> recordName key
      createDirectoryIfMissing True (mount </> "var" </> "testbed-cache")
      createDirectoryIfMissing True (mount </> "store" </> "aaa-hello" </> "bin")
      createDirectoryIfMissing True (mount </> "store" </> "bbb-real" </> "bin")
      writeFile (mount </> "store" </> "bbb-real" </> "bin" </> "hello") "bin"
      createSymbolicLink "/nix/store/bbb-real/bin/hello" (mount </> "store" </> "aaa-hello" </> "bin" </> "hello")
      writeFile cacheFile (unlines ("/nix/store/aaa-hello/bin/hello" : key))
      readCache (Just mount) key `shouldReturn` Just "/nix/store/aaa-hello/bin/hello"
      readCache (Just mount) ["nixpkgs", "pkgs", "other", "hello"] `shouldReturn` Nothing
      writeFile cacheFile (unlines ("/nix/store/missing/bin/hello" : key))
      readCache (Just mount) key `shouldReturn` Nothing
  describe "a program that cannot be had" $ do
    it "skips the test, with the reason" $ withWorkspace $ \w ->
      run w (command "no-such-command") [] ""
        `skips` "no-such-command cannot be had: not on the PATH"
    it "skips the test at once when an action asks for it" $ withWorkspace $ \w ->
      start w (command "sleep") ["1000"] (Answers (void (run w (command "no-such-command") [] "")))
        `skips` "no-such-command cannot be had"
    it "fails the test if TESTBED_NO_SKIP is set" $
      with "TESTBED_NO_SKIP" (Just "1") . withWorkspace $ \w ->
        run w (command "no-such-command") [] ""
          `shouldThrow` (== ProgramError "no-such-command cannot be had: not on the PATH")
  describe "inVariable" $ do
    let named = inVariable "TESTBED_SPEC_PROGRAM" (command "no-such-command")
    it "runs the program that the variable names" $ withWorkspace $ \w -> do
      (_, path, _) <- run w (command "sh") ["-c", "command -v cat"] ""
      with "TESTBED_SPEC_PROGRAM" (Just (C.unpack (C.strip path))) $
        run w named [] "text" `shouldReturn` (ExitSuccess, "text", "")
    it "skips the test if the variable names no program" $ withWorkspace $ \w ->
      forM_ ["/no/such/file", "/etc/passwd", "/"] $ \path ->
        with "TESTBED_SPEC_PROGRAM" (Just path) $
          run w named [] "" `skips` ("TESTBED_SPEC_PROGRAM names " <> path)
    it "says that the variable is not set" $ withWorkspace $ \w ->
      with "TESTBED_SPEC_PROGRAM" Nothing $ run w named [] "" `skips` "TESTBED_SPEC_PROGRAM is not set"
  describe "a workspace" $ do
    it "removes its folder, whatever its permissions are" $ do
      path <- withWorkspace $ \w -> do
        let inner = folder w <> "/locked"
        createDirectory inner
        writeFile (inner <> "/file") "text"
        setPermissions inner . setOwnerWritable False =<< getPermissions inner
        listDirectory (folder w) `shouldReturn` ["locked"]
        pure (folder w)
      doesPathExist path `shouldReturn` False
    it "cannot be used after its end" $ do
      ended <- withWorkspace pure
      run ended (command "true") [] "" `shouldThrow` anyException
    it "gives ports that a server can take, each once" $ withWorkspace $ \w -> do
      ports <- mapM (const (freePort w)) [1 .. 20 :: Int]
      nub ports `shouldBe` ports
      forM_ ports $ \port -> bracket (socket AF_INET Stream defaultProtocol) close $ \s ->
        bind s (SockAddrInet (fromIntegral port) 0)
    it "knows a port that somebody listens on, by either family of addresses" $
      forM_ [(AF_INET, SockAddrInet 0 0x0100007f), (AF_INET6, SockAddrInet6 0 0 (0, 0, 0, 1) 0)] $
        \(family, address) -> bracket (socket family Stream defaultProtocol) close $ \s -> do
          bind s address
          listen s 1
          port <- socketPort s
          isFree (fromIntegral port) `shouldReturn` False
    it "keeps its ports from other runs of tests" $ do
      let taken port = leaseNamed ("port-" <> show port) >>= maybe (pure True) (\l -> False <$ release l)
      port <- withWorkspace $ \w -> do
        port <- freePort w
        taken port `shouldReturn` True
        pure port
      taken port `shouldReturn` False
    it "keeps no port or name through a program that starts at the same time" $ do
      let sleeper = createProcess (proc "cat" []) {std_in = CreatePipe}
          end (input, _, _, process) = mapM_ hClose input >> void (waitForProcess process)
          named n = leaseNamed ("spec-" <> show (n :: Int))
          use = forM [1 .. 200] $ \n -> do
            mapM_ release =<< named n
            leasePort
      bracket (concurrently (replicateM 200 sleeper) use) (mapM_ end . fst) $ \(_, leases) -> do
        forM_ leases $ \(port, lease) -> do
          bracket (socket AF_INET Stream defaultProtocol) close $ \s ->
            bind s (SockAddrInet (fromIntegral port) 0)
          release lease
        forM_ [1 .. 200] $ \n -> named n >>= maybe (expectationFailure "a name is still taken") release
    it "shows the last lines of its servers when the test fails" $
      withVictim ["fail"] $ \process _ err -> do
        text <- C.hGetContents err
        text `shouldSatisfy` ("testbed: the last lines of " `C.isInfixOf`)
        text `shouldSatisfy` ("  up\n" `C.isInfixOf`)
        waitForProcess process `shouldReturn` ExitFailure 1
    it "is cleaned up when the tests are killed" $
      withVictim [] $ \process out _ -> do
        said <- C.words <$> C.hGetLine out
        mapM_ (signalProcess sigKILL) =<< getPid process
        void $ waitForProcess process
        case map C.unpack said of
          [path, server, child] -> do
            retrying $ (\there -> if there then Nothing else Just ()) <$> doesPathExist path
            forM_ [server, child] waitGone
          _ -> expectationFailure ("not what the victim should say: " <> show said)
        hClose out

-- | What holds for every program, in a container or not, given a shell
programs :: Program -> Spec
programs sh = do
  describe "run" $ do
    it "gives the exit code, the output and the errors" $ withWorkspace $ \w ->
      run w sh ["-c", "cat; echo wrong >&2; exit 3"] "text" `shouldReturn` (ExitFailure 3, "text", "wrong\n")
    it "passes a large input" $ withWorkspace $ \w -> do
      let input = C.replicate 5000000 'x'
      (code, out, _) <- run w sh ["-c", "cat"] input
      code `shouldBe` ExitSuccess
      unless (out == input) $ expectationFailure ("got " <> show (C.length out) <> " bytes")
    it "gives the code of a signal as a shell does" $ withWorkspace $ \w -> do
      (code, _, _) <- run w sh ["-c", "kill -9 $$"] ""
      code `shouldBe` ExitFailure 137
    it "gives the program's own code where Podman has the same" $ withWorkspace $ \w -> do
      (code, _, _) <- run w sh ["-c", "exit 125"] ""
      code `shouldBe` ExitFailure 125
    it "makes files of the user, in the folder of the workspace" $ withWorkspace $ \w -> do
      _ <- run w sh ["-c", "echo text > file; test $HOME = $PWD"] "" >>= \r -> r `shouldBe` (ExitSuccess, "", "")
      readFile (folder w <> "/file") `shouldReturn` "text\n"
      owner <- fileOwner <$> getFileStatus (folder w <> "/file")
      user <- getEffectiveUserID
      owner `shouldBe` user
    it "fails if the program does not end in time" $ withWorkspaceOf 0 $ \w ->
      run w sh ["-c", "sleep 1000"] "" `failsWith` "has not ended in time"
  describe "a server" $ do
    let waiting = "while [ ! -e go ]; do sleep 0.02; done; echo gone; sleep 1000 & wait"
    it "is ready when it has printed a text, and stops" $ withWorkspace $ \w -> do
      server <- start w sh ["-c", "trap 'echo bye; exit 7' TERM; echo up >&2; sleep 1000 & wait"] (Prints "up\n")
      stop server `shouldReturn` ExitFailure 7
      output server `shouldReturn` "up\nbye\n"
      stop server `shouldReturn` ExitFailure 7
    it "is ready when an action answers" $ withWorkspace $ \w -> do
      tries <- newIORef (0 :: Int)
      server <- start w sh ["-c", "sleep 1000"] . Answers $ do
        n <- atomicModifyIORef' tries (\n -> (n + 1, n + 1))
        unless (n == 3) $ ioError (userError "not yet")
      readIORef tries `shouldReturn` 3
      kill server
      stop server `shouldReturn` ExitFailure 137
    it "fails if it ends before it is ready" $ withWorkspace $ \w ->
      start w sh ["-c", "echo no room; exit 4"] (Prints "up") `failsWith` "no room"
    it "fails if it is not ready in time, with the last trouble" $ withWorkspaceOf 300000 $ \w ->
      start w sh ["-c", "sleep 1000"] (Answers (ioError (userError "no answer"))) `failsWith` "no answer"
    it "halts while it is frozen" $ withWorkspace $ \w -> do
      server <- start w sh ["-c", "echo up; " <> waiting] (Prints "up\n")
      freeze server
      freeze server
      writeFile (folder w <> "/go") ""
      -- it can only print after it is thawed, and so after this
      output server `shouldReturn` "up\n"
      thaw server
      retrying $ (\text -> if text == "up\ngone\n" then Just () else Nothing) <$> output server
    it "stops while it is frozen" $ withWorkspace $ \w -> do
      server <- start w sh ["-c", "trap 'exit 7' TERM; echo up; sleep 1000 & wait"] (Prints "up\n")
      freeze server
      stop server `shouldReturn` ExitFailure 7
      freeze server `failsWith` "it has ended"
    it "can start again at once in the same place" $ withWorkspace $ \w -> forM_ [1 .. 3 :: Int] $ \_ -> do
      let script = "mkdir place && trap 'rmdir place; exit 0' TERM && echo up; sleep 1000 & wait"
      server <- start w sh ["-c", script] (Prints "up\n")
      stop server `shouldReturn` ExitSuccess

busybox :: String -> Program
busybox = absent . image "docker.io/library/busybox:1.37.0"

-- | The same program, for a computer that does not have it
absent :: Program -> Program
absent = inVariable "TESTBED_SPEC_NEVER_SET"

-- | A commit of nixpkgs that is not the one of testbed
anotherNixpkgs :: String
anotherNixpkgs = "c0e0185d28c3e3e945c9a937dc59cc1f7ea5c684"

connectTo :: Int -> IO ()
connectTo port = bracket (socket AF_INET Stream defaultProtocol) close $ \s ->
  connect s (SockAddrInet (fromIntegral port) (tupleToHostAddress (127, 0, 0, 1)))

-- | An orphan is gone, or waits for the first process of the system to reap it
waitGone :: String -> IO ()
waitGone number =
  retrying $
    try (C.readFile ("/proc/" <> number <> "/stat")) >>= \case
      Left e | isDoesNotExistError e -> pure (Just ())
      Left e -> throwIO e
      Right stat -> pure (if ") Z" `C.isInfixOf` stat then Just () else Nothing)

-- | The variable is unset here: whoever runs these tests may have set it.
skips :: IO a -> String -> Expectation
skips action reason =
  try (with "TESTBED_NO_SKIP" Nothing action) >>= \case
    Left (Pending _ (Just text)) -> text `shouldSatisfy` (reason `isInfixOf`)
    Left other -> throwIO other
    Right _ -> expectationFailure "the program could be had"

failsWith :: IO a -> String -> Expectation
failsWith action reason = void action `shouldThrow` \(ProgramError text) -> reason `isInfixOf` text

with :: String -> Maybe String -> IO a -> IO a
with name value = bracket (lookupEnv name <* put value) put . const
  where
    put = maybe (unsetEnv name) (setEnv name)
