-- | A test run in miniature, in a process of its own: a workspace with a server
-- that has a child. It prints its folder and the numbers of both, and then
-- waits, or fails.
module Victim (victim, withVictim) where

import Data.ByteString.Char8 qualified as C
import System.Environment (getExecutablePath)
import System.IO (Handle, hFlush, stdout)
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), proc, withCreateProcess)
import Testbed

victim :: [String] -> IO ()
victim arguments = withWorkspace $ \w -> do
  server <- start w (command "sh") ["-c", "sleep 1000 & echo $$ $!; echo up; wait"] (Prints "up\n")
  C.putStrLn . C.unwords . (C.pack (folder w) :) . take 2 . C.words =<< output server
  hFlush stdout
  if arguments == ["fail"] then ioError (userError "the test fails") else () <$ getLine

-- | Do something with a victim, given what it prints and its errors.
withVictim :: [String] -> (ProcessHandle -> Handle -> Handle -> IO a) -> IO a
withVictim arguments action = do
  self <- getExecutablePath
  let this = (proc self ("victim" : arguments)) {std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe}
  withCreateProcess this $ \_ out err process -> case (out, err) of
    (Just o, Just e) -> action process o e
    _ -> error "Victim.withVictim: no pipes"
