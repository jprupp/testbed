{-# LANGUAGE CApiFFI #-}

-- |
-- Portability: Linux
--
-- Internal, and may change in any release. Processes: the calls of Linux that no
-- library has.
module Testbed.Internal.System
  ( whenEnded,
    killGroup,
    signalLeader,
    signalGroup,
    whenStopped,
    retrying,
  )
where

import Control.Concurrent (threadDelay, threadWaitRead)
import Control.Exception (bracket, throwIO, try)
import Data.ByteString.Char8 qualified as C
import Foreign.C (CLong (..), throwErrnoIfMinus1)
import GHC.Conc (closeFdWith)
import System.Directory (listDirectory)
import System.IO.Error (isDoesNotExistError)
import System.Posix.IO (closeFd)
import System.Posix.Signals (Signal, sigKILL, signalProcess, signalProcessGroup)
import System.Posix.Types (CPid (..), Fd, ProcessID)

foreign import capi unsafe "unistd.h syscall" c_syscall :: CLong -> CLong -> CLong -> IO CLong

foreign import capi "sys/syscall.h value SYS_pidfd_open" pidfdOpen :: CLong

-- | Wait until a child process has ended, and leave it unreaped: until someone
-- reaps it, its number belongs to no other process.
whenEnded :: ProcessID -> IO ()
whenEnded (CPid number) = bracket open (closeFdWith closeFd) threadWaitRead
  where
    -- the kernel closes this descriptor in child processes by itself
    open :: IO Fd
    open = fromIntegral <$> throwErrnoIfMinus1 "pidfd_open" (c_syscall pidfdOpen (fromIntegral number) 0)

-- | Kill every process of a group.
killGroup :: ProcessID -> IO ()
killGroup = signalGroup sigKILL

signalGroup :: Signal -> ProcessID -> IO ()
signalGroup signal = unlessGone . signalProcessGroup signal

-- | Signal the first process of a group alone.
signalLeader :: Signal -> ProcessID -> IO ()
signalLeader signal = unlessGone . signalProcess signal

-- | A process that has ended needs no signal
unlessGone :: IO () -> IO ()
unlessGone action = try action >>= either (\e -> if isDoesNotExistError e then pure () else throwIO e) pure

-- | Wait until every thread of a process has come to the halt that SIGSTOP asks
-- for. The kernel gives no event for it that leaves the process unreaped.
whenStopped :: ProcessID -> IO ()
whenStopped number = retrying $ do
  threads <- listDirectory tasks
  states <- mapM stateOf threads
  pure (if all (`elem` "TtZX") states then Just () else Nothing)
  where
    tasks = "/proc/" <> show number <> "/task"
    stateOf thread =
      try (C.readFile (tasks <> "/" <> thread <> "/stat")) >>= \case
        Left e | isDoesNotExistError e -> pure 'X'
        Left e -> throwIO e
        -- the state follows the name, which is in brackets and may hold any text
        Right text -> pure (C.head (C.drop 1 (snd (C.breakEnd (== ')') text))))

-- | Try something until it gives a result, more slowly each time: from every 5
-- milliseconds to every 250.
retrying :: IO (Maybe a) -> IO a
retrying action = go 5000
  where
    go delay =
      action >>= \case
        Just result -> pure result
        Nothing -> do
          threadDelay delay -- pacing: there is no event to wait for
          go (min 250000 (delay * 13 `div` 10))
