{- | The daemon's serve loop: a Unix socket in front of a request handler. The
handler is a parameter, so this library does not depend on Agda.
-}
module AgdaMCP.Protocol.Server (
  Server (..),
  AlreadyServed (..),
  serve,
) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Async (cancel, link, withAsync)
import Control.Concurrent.MVar (
  MVar,
  newEmptyMVar,
  newMVar,
  takeMVar,
  tryPutMVar,
  withMVar,
 )
import Control.Concurrent.STM (
  TVar,
  atomically,
  check,
  modifyTVar',
  newTVarIO,
  readTVar,
  writeTVar,
 )
import Control.Exception (
  Exception,
  IOException,
  catch,
  finally,
  throwIO,
  try,
 )
import Control.Monad (forever, void)
import Data.Aeson (Value)
import GHC.Clock (getMonotonicTime)
import Network.Socket (
  Family (AF_UNIX),
  SockAddr (SockAddrUnix),
  Socket,
  SocketType (Stream),
  accept,
  bind,
  close,
  defaultProtocol,
  listen,
  socket,
  socketToHandle,
 )
import System.Directory (doesFileExist, removeFile)
import System.FileLock (SharedExclusive (Exclusive), tryLockFile, unlockFile)
import System.IO (Handle, IOMode (ReadWriteMode), hClose)
import System.Posix.Process (getProcessID)

import AgdaMCP.Protocol (
  BuildIdentity,
  Control (..),
  HelloRequest (..),
  HelloResponse (..),
  MalformedLine,
  Status (..),
  Stopping (..),
  protocolVersion,
  receive,
  send,
 )
import AgdaMCP.Protocol.Paths (Paths (..))

data Server = Server
  { serverRoot :: FilePath
  , serverPaths :: Paths
  , serverBuild :: BuildIdentity
  , serverIdleTimeout :: Int
  -- ^ Seconds without a request after which the server exits.
  , serverReady :: IO ()
  {- ^ Run once the socket is listening. The daemon prints @ready@ to the pipe
  its parent is waiting on.
  -}
  , serverHandler :: Value -> IO Value
  -- ^ Answers one request. Calls are serialised; no two run at once.
  }

-- | Another server holds the daemon lock of these paths.
newtype AlreadyServed = AlreadyServed FilePath
  deriving (Show)

instance Exception AlreadyServed

{- | Serve until told to stop or left idle. In order: take the daemon lock
(throwing `AlreadyServed` if another server holds it), unlink a stale socket,
bind and listen, signal readiness, then loop. Each connection runs in its own
thread, which answers the hello or a control at once and then waits its turn
for the handler. Shutdown closes the listener and unlinks the socket first,
then waits for in-flight connections.
-}
serve :: Server -> IO ()
serve server = do
  held <- tryLockFile (daemonLockPath paths) Exclusive
  case held of
    Nothing -> throwIO $ AlreadyServed $ serverRoot server
    Just lock -> (`finally` unlockFile lock) $ do
      removeIfPresent $ socketPath paths
      listener <- socket AF_UNIX Stream defaultProtocol
      bind listener $ SockAddrUnix $ socketPath paths
      listen listener 16
      turn <- newMVar ()
      stopRequested <- newEmptyMVar
      inFlight <- newTVarIO 0
      lastActivity <- newTVarIO =<< getMonotonicTime
      let session =
            Session
              { server = server
              , turn = turn
              , stopRequested = stopRequested
              , inFlight = inFlight
              , lastActivity = lastActivity
              }
      withAsync (acceptLoop session listener) $ \acceptor ->
        withThread (idleWatch session) $ do
          link acceptor
          serverReady server
          takeMVar stopRequested
          -- Stop taking connections before the in-flight ones drain, so a
          -- late client finds no socket rather than an unanswered one. The
          -- acceptor goes first: closing the listener under it would end it
          -- with an error, and it is linked.
          cancel acceptor
          close listener
          removeIfPresent $ socketPath paths
          atomically $ readTVar inFlight >>= check . (== 0)
 where
  paths = serverPaths server

-- | What the connection handlers and the idle watcher share.
data Session = Session
  { server :: Server
  , turn :: MVar ()
  , stopRequested :: MVar ()
  , inFlight :: TVar Int
  , lastActivity :: TVar Double
  -- ^ Monotonic seconds at the end of the latest connection.
  }

{- | Run the body with a thread alongside it, killed when the body finishes.
Linked, so the thread dying takes the server down rather than leaving it deaf.
-}
withThread :: IO () -> IO a -> IO a
withThread action body = withAsync action $ \thread -> link thread >> body

removeIfPresent :: FilePath -> IO ()
removeIfPresent path = do
  present <- doesFileExist path
  if present then removeFile path else pure ()

{- | Accept connections until killed. The in-flight count is raised here rather
than in the connection's thread, so shutdown never sees a connection that has
been accepted but not yet counted.
-}
acceptLoop :: Session -> Socket -> IO ()
acceptLoop session listener = forever $ do
  (connection, _) <- accept listener
  atomically $ modifyTVar' (inFlight session) (+ 1)
  void $ forkIO $ serveConnection session connection `finally` finish
 where
  finish = do
    now <- getMonotonicTime
    atomically $ do
      modifyTVar' (inFlight session) (subtract 1)
      writeTVar (lastActivity session) now

{- | One connection: the hello or control line, then for an accepted hello the
request. The handler runs to completion whatever the client does; a write that
fails because the client has gone is dropped.
-}
serveConnection :: Session -> Socket -> IO ()
serveConnection session connection = do
  handle_ <- socketToHandle connection ReadWriteMode
  (exchange handle_ `catch` clientGone `catch` malformed)
    `finally` void (try (hClose handle_) :: IO (Either IOException ()))
 where
  exchange :: Handle -> IO ()
  exchange handle_ = do
    hello <- receive handle_
    case hello of
      Nothing -> pure ()
      Just (HelloControl ControlStatus) -> do
        pid <- getProcessID
        send
          handle_
          Status
            { statusRoot = serverRoot $ server session
            , statusPid = fromIntegral pid
            , statusBuild = build
            }
      Just (HelloControl ControlStop) -> do
        send handle_ Stopping
        void $ tryPutMVar (stopRequested session) ()
      Just (HelloBuild version theirs)
        | theirs /= build -> send handle_ $ BuildMismatch build
        | version /= protocolVersion ->
            send handle_ $ ProtocolMismatch protocolVersion
        | otherwise -> do
            send handle_ HelloOk
            request <- receive handle_
            maybe (pure ()) (\r -> send handle_ =<< handleInTurn r) request

  build = serverBuild $ server session

  handleInTurn request =
    withMVar (turn session) $ \() -> serverHandler (server session) request

  clientGone :: IOException -> IO ()
  clientGone _ = pure ()

  malformed :: MalformedLine -> IO ()
  malformed _ = pure ()

{- | Fire the shutdown once no connection has been open for the idle timeout.
The clock is read again after every sleep, so a connection that arrives while
sleeping pushes the deadline out.
-}
idleWatch :: Session -> IO ()
idleWatch session = forever $ do
  now <- getMonotonicTime
  (open, latest) <-
    atomically $
      (,) <$> readTVar (inFlight session) <*> readTVar (lastActivity session)
  let deadline = latest + fromIntegral (serverIdleTimeout $ server session)
  if open == 0 && now >= deadline
    then do
      void $ tryPutMVar (stopRequested session) ()
      threadDelay maxBound
    else threadDelay $ max 100000 $ ceiling $ (deadline - now) * 1000000
