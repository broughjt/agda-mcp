{-# LANGUAGE OverloadedStrings #-}

{- | The client side of the daemon: one connection per request, and the
connect protocol that starts or replaces a daemon on the way.
-}
module AgdaMCP.Protocol.Client (
  Plumbing (..),
  Daemon (..),
  locateDaemon,
  openConnection,
  hello,
  request,
  stop,
  status,
  withDaemon,
  withRunning,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (
  Exception,
  IOException,
  bracket,
  displayException,
  finally,
  handle,
  onException,
  throwIO,
  try,
 )
import Data.Aeson (FromJSON, Value)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text.IO
import GHC.Clock (getMonotonicTime)
import Network.Socket (
  Family (AF_UNIX),
  SockAddr (SockAddrUnix),
  SocketType (Stream),
  connect,
  defaultProtocol,
  socket,
  socketToHandle,
 )
import System.Directory (
  createDirectoryIfMissing,
  doesFileExist,
  findExecutable,
  removeFile,
 )
import System.FileLock (
  SharedExclusive (Exclusive),
  tryLockFile,
  unlockFile,
  withFileLock,
 )
import System.IO (
  Handle,
  IOMode (AppendMode, ReadWriteMode),
  hClose,
  hGetLine,
  openFile,
  stderr,
 )
import System.Process (
  CreateProcess (..),
  StdStream (CreatePipe, NoStream, UseHandle),
  createProcess,
  getPid,
  proc,
 )
import System.Timeout (timeout)

import AgdaMCP.Protocol (
  BuildIdentity (..),
  Control (..),
  HelloRequest (..),
  HelloResponse (..),
  MalformedLine (..),
  Status,
  Stopping,
  daemonName,
  identifyBuild,
  protocolVersion,
  receive,
  send,
 )
import AgdaMCP.Protocol.Paths (Paths (..), findDaemonDirectory, pathsIn)

{- | The daemon could not be reached or did not answer: nothing was answered,
so the client reports the text.
-}
newtype Plumbing = Plumbing Text
  deriving (Show)

instance Exception Plumbing

-- | The daemon a client addresses, and how to start it when none is listening.
data Daemon = Daemon
  { daemonRoot :: FilePath
  , daemonDirectory :: FilePath
  , daemonExecutable :: FilePath
  , daemonBuild :: BuildIdentity
  , daemonIdleTimeout :: Int
  -- ^ Seconds without a request after which a daemon this client starts exits.
  , daemonNotice :: Text -> IO ()
  -- ^ Told when a daemon is started or replaced.
  }

{- | The daemon for a project root: the executable found on @PATH@, and the
root's directory under this user's runtime directory. Notices go to stderr.
-}
locateDaemon :: FilePath -> Int -> IO Daemon
locateDaemon root idleTimeout = do
  executable <-
    findExecutable daemonName
      >>= maybe
        (throwIO $ Plumbing $ Text.pack daemonName <> " is not on PATH")
        pure
  build <- identifyBuild executable
  directory <- findDaemonDirectory root
  pure
    Daemon
      { daemonRoot = root
      , daemonDirectory = directory
      , daemonExecutable = executable
      , daemonBuild = build
      , daemonIdleTimeout = idleTimeout
      , daemonNotice = Text.IO.hPutStrLn stderr
      }

{- | Connect to the daemon's socket, without starting one. The handle is the
connection: every line of the exchange goes through this one, since a second
handle on the same socket would buffer separately and could consume the
other's input.
-}
openConnection :: Paths -> IO Handle
openConnection paths = do
  connection <- socket AF_UNIX Stream defaultProtocol
  connect connection $ SockAddrUnix $ socketPath paths
  socketToHandle connection ReadWriteMode

{- | Send the hello and read the reply. @Nothing@ means the daemon closed
before replying and the request never started, so the caller may retry once.
-}
hello :: Handle -> BuildIdentity -> IO (Maybe HelloResponse)
hello connection build = do
  send connection $ HelloBuild protocolVersion build
  receive connection

-- | Send one request after a successful hello and read its response.
request :: Handle -> Value -> IO Value
request connection body = send connection body >> answer connection

-- | Send the stop control in place of the hello.
stop :: Handle -> IO Stopping
stop connection = send connection (HelloControl ControlStop) >> answer connection

-- | Send the status control in place of the hello.
status :: Handle -> IO Status
status connection =
  send connection (HelloControl ControlStatus) >> answer connection

answer :: (FromJSON a) => Handle -> IO a
answer connection =
  receive connection
    >>= maybe
      ( throwIO $
          Plumbing $
            Text.pack daemonName <> " closed the connection without answering"
      )
      pure

{- | Run an action against the daemon, starting one if none is listening and
replacing one of another build. The handle has exchanged the hello, so the
action sends the request.
-}
withDaemon :: Daemon -> (Handle -> IO a) -> IO a
withDaemon daemon body = do
  createDirectoryIfMissing True $ daemonDirectory daemon
  let handshake retry replace = do
        connection <- connectOrSpawn daemon
        reply <-
          hello connection (daemonBuild daemon) `onException` hClose connection
        case reply of
          Just HelloOk -> pure connection
          -- EOF before the reply: the daemon closed its listener between our
          -- connect and its accept, so the request never started.
          Nothing
            | retry -> hClose connection >> handshake False replace
            | otherwise -> do
                hClose connection
                throwIO $
                  Plumbing $
                    Text.pack daemonName
                      <> " closed the connection before answering"
          Just (BuildMismatch _)
            | replace -> do
                hClose connection
                stopAndAwait daemon
                handshake retry False
            | otherwise -> do
                hClose connection
                throwIO $
                  Plumbing $
                    "the "
                      <> Text.pack daemonName
                      <> " that replaced the old one is a different build again"
          Just (ProtocolMismatch version) -> do
            hClose connection
            throwIO $
              Plumbing $
                Text.pack (daemonExecutable daemon)
                  <> " speaks protocol "
                  <> Text.pack (show version)
                  <> ", but this client speaks "
                  <> Text.pack (show protocolVersion)
  bracket (handshake True True) hClose $ \connection ->
    handle lost $ handle malformed $ body connection
 where
  paths = pathsIn $ daemonDirectory daemon

  lost :: IOException -> IO a
  lost e = throwIO $ Plumbing $ Text.pack (displayException e) `seeing` paths

  malformed :: MalformedLine -> IO a
  malformed (MalformedLine message) =
    throwIO $
      Plumbing $
        (Text.pack daemonName <> " sent a malformed line: " <> Text.pack message)
          `seeing` paths

{- | Run an action on a fresh connection to the daemon in a directory if one is
listening, and answer @Nothing@ without starting one otherwise. No hello is
exchanged, so this is for the controls.
-}
withRunning :: FilePath -> (Handle -> IO a) -> IO (Maybe a)
withRunning directory body = do
  opened <- try $ openConnection $ pathsIn directory
  case opened of
    Left (_ :: IOException) -> pure Nothing
    Right connection ->
      Just <$> bracket (pure connection) hClose body

seeing :: Text -> Paths -> Text
seeing message paths = message <> "; see " <> Text.pack (logPath paths)

{- | Connect; failing that, take the spawn lock and connect again, since a
client that lost the race finds the daemon the winner started; still failing,
prove no daemon is alive by taking its lock, then spawn one and wait for it to
say it is ready.
-}
connectOrSpawn :: Daemon -> IO Handle
connectOrSpawn daemon = do
  first <- try $ openConnection paths
  case first of
    Right connection -> pure connection
    Left (_ :: IOException) ->
      withFileLock (spawnLockPath paths) Exclusive $ \_ -> do
        deadline <- (+ 10) <$> getMonotonicTime
        let attempt = do
              again <- try $ openConnection paths
              case again of
                Right connection -> pure connection
                Left (_ :: IOException) -> do
                  free <- tryLockFile (daemonLockPath paths) Exclusive
                  case free of
                    Just lock -> do
                      unlockFile lock
                      removeIfPresent $ socketPath paths
                      spawn daemon
                      handle unreachable $ openConnection paths
                    -- A daemon holds its lock but takes no connections: it is
                    -- starting under someone else's hand, or draining before
                    -- exit. Either resolves shortly.
                    Nothing -> do
                      now <- getMonotonicTime
                      if now > deadline
                        then
                          throwIO $
                            Plumbing $
                              ( "an "
                                  <> Text.pack daemonName
                                  <> " holds the lock for this project but is not accepting connections"
                              )
                                `seeing` paths
                        else threadDelay 100000 >> attempt
        attempt
 where
  paths = pathsIn $ daemonDirectory daemon

  unreachable :: IOException -> IO a
  unreachable e =
    throwIO $
      Plumbing $
        ( Text.pack daemonName
            <> " said it was ready but cannot be reached: "
            <> Text.pack (displayException e)
        )
          `seeing` paths

{- | Start the daemon in the background and wait for its readiness line on the
pipe it inherits.
-}
spawn :: Daemon -> IO ()
spawn daemon = do
  logHandle <- openFile (logPath paths) AppendMode
  (_, out, _, process) <-
    createProcess
      (proc (daemonExecutable daemon) arguments)
        { cwd = Just $ daemonRoot daemon
        , new_session = True
        , std_in = NoStream
        , std_out = CreatePipe
        , std_err = UseHandle logHandle
        , close_fds = True
        }
  hClose logHandle
  pipe <-
    maybe
      (throwIO $ Plumbing "the daemon's readiness pipe was not created")
      pure
      out
  ready <-
    ( timeout readinessDeadline (try (hGetLine pipe)) ::
        IO (Maybe (Either IOException String))
    )
      `finally` hClose pipe
  case ready of
    Just (Right "ready") -> do
      pid <- getPid process
      daemonNotice daemon $
        "started "
          <> Text.pack daemonName
          <> " for "
          <> Text.pack (daemonRoot daemon)
          <> maybe "" (\p -> " (pid " <> Text.pack (show p) <> ")") pid
    Just _ -> do
      trailer <- logTail paths
      throwIO $
        Plumbing $
          Text.pack daemonName <> " exited before it was ready" <> trailer
    Nothing ->
      throwIO $
        Plumbing $
          (Text.pack daemonName <> " did not become ready within 10 seconds")
            `seeing` paths
 where
  paths = pathsIn $ daemonDirectory daemon
  build = daemonBuild daemon
  arguments =
    [ "--root"
    , daemonRoot daemon
    , "--directory"
    , daemonDirectory daemon
    , "--idle-timeout"
    , show $ daemonIdleTimeout daemon
    , "--build-executable"
    , buildExecutable build
    , "--build-size"
    , show $ buildSize build
    , "--build-modified"
    , show $ buildModified build
    ]

readinessDeadline :: Int
readinessDeadline = 10 * 1000000

-- | The last lines of the daemon's log, for a spawn that died.
logTail :: Paths -> IO Text
logTail paths = do
  present <- doesFileExist $ logPath paths
  if not present
    then pure ""
    else do
      contents <- Text.IO.readFile $ logPath paths
      let trailing = reverse $ take 20 $ reverse $ Text.lines contents
      pure $
        if null trailing
          then ""
          else
            "; the end of "
              <> Text.pack (logPath paths)
              <> ":\n"
              <> Text.unlines trailing

{- | Ask the daemon of another build to stop, wait for its lock to come free,
and say so once. The spawn that follows takes the lock.
-}
stopAndAwait :: Daemon -> IO ()
stopAndAwait daemon = do
  connection <- openConnection paths
  _ <- stop connection `finally` hClose connection
  deadline <- (+ 10) <$> getMonotonicTime
  let await = do
        free <- tryLockFile (daemonLockPath paths) Exclusive
        case free of
          Just lock -> unlockFile lock
          Nothing -> do
            now <- getMonotonicTime
            if now > deadline
              then
                throwIO $
                  Plumbing $
                    ( "the "
                        <> Text.pack daemonName
                        <> " of another build did not exit within 10 seconds of being asked to"
                    )
                      `seeing` paths
              else threadDelay 100000 >> await
  await
  daemonNotice daemon $
    "restarted "
      <> Text.pack daemonName
      <> " for "
      <> Text.pack (daemonRoot daemon)
      <> ": build changed"
 where
  paths = pathsIn $ daemonDirectory daemon

removeIfPresent :: FilePath -> IO ()
removeIfPresent path = do
  present <- doesFileExist path
  if present then removeFile path else pure ()
