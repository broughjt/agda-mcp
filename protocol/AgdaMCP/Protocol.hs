{-# LANGUAGE OverloadedStrings #-}

{- | The wire protocol between a client and the daemon. Newline-delimited JSON
over a Unix socket, with one request per connection. The first line each way is
the hello, which never changes shape so that a daemon of another build or
another protocol version can always be recognized. A control line may stand in
for it.
-}
module AgdaMCP.Protocol (
  daemonName,
  protocolVersion,
  BuildIdentity (..),
  identifyBuild,
  Control (..),
  HelloRequest (..),
  HelloResponse (..),
  Stopping (..),
  Status (..),
  MalformedLine (..),
  send,
  receive,
) where

import Control.Exception (Exception, throwIO)
import Data.Aeson (
  FromJSON (..),
  ToJSON (..),
  Value,
  eitherDecodeStrict,
  encode,
  object,
  withObject,
  withText,
  (.:),
  (.=),
 )
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types qualified as Aeson
import Data.ByteString.Char8 qualified as ByteString
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Text (Text)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import System.Directory (getFileSize, getModificationTime)
import System.IO (Handle, hFlush, hIsEOF)

-- | The daemon's executable, which clients search @PATH@ for.
daemonName :: String
daemonName = "agda-mcp-daemon"

-- | Raised whenever a line after the hello changes shape or meaning.
protocolVersion :: Int
protocolVersion = 1

{- | Which build of the daemon an executable file is. The path alone is not
enough: cabal rewrites the same path with a new modification time, and Nix
gives a new path with the modification time pinned to the epoch.
-}
data BuildIdentity = BuildIdentity
  { buildExecutable :: FilePath
  , buildSize :: Integer
  , buildModified :: Integer
  -- ^ Modification time as POSIX seconds.
  }
  deriving (Eq, Show)

identifyBuild :: FilePath -> IO BuildIdentity
identifyBuild executable = do
  size <- getFileSize executable
  modified <- getModificationTime executable
  pure
    BuildIdentity
      { buildExecutable = executable
      , buildSize = size
      , buildModified = floor $ utcTimeToPOSIXSeconds modified
      }

data Control = ControlStop | ControlStatus
  deriving (Eq, Show)

-- | The client's first line.
data HelloRequest
  = {- | The client's protocol version, and the build of the daemon it would
    start.
    -}
    HelloBuild Int BuildIdentity
  | {- | Honoured whatever the build, so a client can stop the daemon it is
    about to replace.
    -}
    HelloControl Control
  deriving (Eq, Show)

-- | The daemon's response to `HelloBuild`. After a mismatch it closes.
data HelloResponse
  = HelloOk
  | BuildMismatch BuildIdentity
  | ProtocolMismatch Int
  deriving (Eq, Show)

-- | The daemon's response to `ControlStop`.
data Stopping = Stopping
  deriving (Eq, Show)

-- | The daemon's response to `ControlStatus`.
data Status = Status
  { statusRoot :: FilePath
  , statusPid :: Int
  , statusBuild :: BuildIdentity
  }
  deriving (Eq, Show)

instance ToJSON BuildIdentity where
  toJSON build =
    object
      [ "executable" .= buildExecutable build
      , "size" .= buildSize build
      , "modified" .= buildModified build
      ]

instance FromJSON BuildIdentity where
  parseJSON = withObject "build" $ \o ->
    BuildIdentity
      <$> o .: "executable"
      <*> o .: "size"
      <*> o .: "modified"

controlName :: Control -> Text
controlName ControlStop = "stop"
controlName ControlStatus = "status"

parseControl :: Value -> Aeson.Parser Control
parseControl = withText "control" $ \name ->
  case name of
    "stop" -> pure ControlStop
    "status" -> pure ControlStatus
    _ -> fail $ "expected stop or status, but got " <> show name

instance ToJSON HelloRequest where
  toJSON (HelloBuild version build) =
    object ["protocol" .= version, "build" .= build]
  toJSON (HelloControl control) = object ["control" .= controlName control]

instance FromJSON HelloRequest where
  parseJSON = withObject "hello" $ \o ->
    case KeyMap.lookup "control" o of
      Just control -> HelloControl <$> parseControl control
      Nothing -> HelloBuild <$> o .: "protocol" <*> o .: "build"

instance ToJSON HelloResponse where
  toJSON HelloOk = object ["hello" .= ("ok" :: Text)]
  toJSON (BuildMismatch build) =
    object ["hello" .= ("build_mismatch" :: Text), "daemon" .= build]
  toJSON (ProtocolMismatch version) =
    object ["hello" .= ("protocol_mismatch" :: Text), "daemon" .= version]

instance FromJSON HelloResponse where
  parseJSON = withObject "hello response" $ \o -> do
    verdict <- o .: "hello"
    case verdict :: Text of
      "ok" -> pure HelloOk
      "build_mismatch" -> BuildMismatch <$> o .: "daemon"
      "protocol_mismatch" -> ProtocolMismatch <$> o .: "daemon"
      _ -> fail $ "expected ok or a mismatch, but got " <> show verdict

instance ToJSON Stopping where
  toJSON Stopping = object ["control" .= ("stopping" :: Text)]

instance FromJSON Stopping where
  parseJSON = withObject "stopping" $ \o -> do
    verdict <- o .: "control"
    case verdict :: Text of
      "stopping" -> pure Stopping
      _ -> fail $ "expected stopping, but got " <> show verdict

instance ToJSON Status where
  toJSON status =
    object
      [ "root" .= statusRoot status
      , "pid" .= statusPid status
      , "build" .= statusBuild status
      ]

instance FromJSON Status where
  parseJSON = withObject "status" $ \o ->
    Status <$> o .: "root" <*> o .: "pid" <*> o .: "build"

-- | A line that arrived but did not decode as the value expected.
newtype MalformedLine = MalformedLine String
  deriving (Show)

instance Exception MalformedLine

{- | Write one value as one line. Framing is sound because the encoder escapes
control characters, so the value never contains a raw newline.
-}
send :: (ToJSON a) => Handle -> a -> IO ()
send handle value = do
  ByteString.Lazy.hPut handle $ encode value <> "\n"
  hFlush handle

{- | Read one line and decode it. @Nothing@ means the peer closed before
sending a line. A line that fails to decode throws `MalformedLine`.
-}
receive :: (FromJSON a) => Handle -> IO (Maybe a)
receive handle = do
  closed <- hIsEOF handle
  if closed
    then pure Nothing
    else do
      line <- ByteString.hGetLine handle
      either (throwIO . MalformedLine) (pure . Just) $ eitherDecodeStrict line
