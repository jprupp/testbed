{-# LANGUAGE CApiFFI #-}

-- | Free ports that parallel runs of tests do not give out twice.
module Testbed.Internal.Ports
  ( Lease,
    release,
    leaseNamed,
    leasePort,
    isFree,
  )
where

import Control.Exception (bracketOnError, throwIO, try)
import Data.Bits (shiftL, (.|.))
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as C
import Foreign.C (CInt (..))
import Network.Socket
  ( Family (AF_UNIX),
    SockAddr (SockAddrUnix),
    Socket,
    SocketType (GeneralSocketType),
    bind,
    close,
    defaultProtocol,
    socket,
  )
import Numeric (readHex)
import System.IO (IOMode (ReadMode), withBinaryFile)
import System.IO.Error (isAlreadyInUseError, isDoesNotExistError)

-- | The use of a name by this process alone, until 'release'. The name is that
-- of a Unix socket without a file, so the kernel frees it if the process dies.
newtype Lease = Lease Socket

release :: Lease -> IO ()
release (Lease s) = close s

-- | Take a name, if no process of this machine has it.
leaseNamed :: String -> IO (Maybe Lease)
leaseNamed name =
  bracketOnError (socket AF_UNIX kept defaultProtocol) close $ \s ->
    try (bind s (SockAddrUnix ('\0' : "testbed-" <> name))) >>= \case
      Right () -> pure (Just (Lease s))
      Left e
        | isAlreadyInUseError e -> Nothing <$ close s
        | otherwise -> throwIO e
  where
    -- A stream whose copy in a program that another thread starts just now is
    -- closed when that program runs. The library has no name for it.
    kept = GeneralSocketType (streamType .|. closeOnExec)

foreign import capi "sys/socket.h value SOCK_STREAM" streamType :: CInt

foreign import capi "sys/socket.h value SOCK_CLOEXEC" closeOnExec :: CInt

-- | A port that is free now, and that no other testbed gives out until 'release'.
--
-- It is below the range from which the system takes the ports of outgoing
-- connections, so that none of those takes it before the server does.
leasePort :: IO (Int, Lease)
leasePort = do
  outgoing <- lowest <$> readFile "/proc/sys/net/ipv4/ip_local_port_range"
  -- a system may use nearly all ports for outgoing connections: then any will do
  let (from, to) = if outgoing > 12000 then (10000, outgoing - 1) else (10000, 65535)
      size = to - from + 1
  start <- (`mod` size) <$> randomNumber
  search [from + (start + n) `mod` size | n <- [0 .. size - 1]]
  where
    lowest text = case words text of
      n : _ -> read n
      [] -> error "Testbed.Internal.Ports.leasePort: the system names no range of ports"
    search [] = ioError (userError "testbed: no port is free")
    search (port : others) =
      leaseNamed ("port-" <> show port) >>= \case
        Nothing -> search others
        Just lease -> do
          free <- isFree port
          if free then pure (port, lease) else release lease >> search others

-- | Whether no socket listens on the port or has a connection from it, on any
-- address.
--
-- The kernel says so. To try the port with a socket of our own could take it: a
-- program that another thread starts just then has a copy of every socket.
isFree :: Int -> IO Bool
isFree port = notElem port . concat <$> mapM used ["/proc/net/tcp", "/proc/net/tcp6"]
  where
    used path =
      try (C.readFile path) >>= \case
        Left e | isDoesNotExistError e -> pure [] -- no such family of addresses here
        Left e -> throwIO e
        Right text -> pure (map (portOf path . C.words) (drop 1 (C.lines text)))
    -- the second word of a line is the address here, as in 0100007F:1F90
    portOf path = \case
      _ : address : _ | [(number, "")] <- readHex (C.unpack (C.takeWhileEnd (/= ':') address)) -> number
      _ -> error ("Testbed.Internal.Ports.isFree: a line of " <> path <> " names no port")

randomNumber :: IO Int
randomNumber = withBinaryFile "/dev/urandom" ReadMode $ \h ->
  B.foldl' (\n byte -> n `shiftL` 8 .|. fromIntegral byte) 0 <$> B.hGet h 4
