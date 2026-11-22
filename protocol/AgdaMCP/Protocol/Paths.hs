{-# LANGUAGE OverloadedStrings #-}

-- | Where the daemon for a project root keeps its socket, log and locks.
module AgdaMCP.Protocol.Paths (
  findProjectRoot,
  rootHash,
  runtimeDirectory,
  runtimeDirectoryFor,
  daemonDirectoryFor,
  findDaemonDirectory,
  Paths (..),
  pathsIn,
) where

import Control.Exception (IOException, try)
import Data.Bits (xor)
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Word (Word64)
import Numeric (showHex)
import System.Directory (
  canonicalizePath,
  createDirectoryIfMissing,
  listDirectory,
 )
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, takeExtension, (</>))
import System.Posix.Files (setFileMode)
import System.Posix.Types (UserID)
import System.Posix.User (getRealUserID)

{- | The project root for a directory, found the way Agda's @findProjectConfig@
finds it: walk up from the canonicalized directory to the first one containing
a file with the @.agda-lib@ extension. Reaching the filesystem root, or a
directory that cannot be read, answers the directory itself.
-}
findProjectRoot :: FilePath -> IO FilePath
findProjectRoot directory = do
  start <- canonicalizePath directory
  let walk candidate = do
        entries <- try $ listDirectory candidate
        case entries of
          Left (_ :: IOException) -> pure start
          Right names
            | any ((== ".agda-lib") . takeExtension) names -> pure candidate
            | parent == candidate -> pure start
            | otherwise -> walk parent
           where
            parent = takeDirectory candidate
  walk start

{- | FNV-1a 64 over the UTF-8 of the root, as sixteen lowercase hex digits.
Written by hand rather than taken from a library so that two builds of the
program compute the same directory for the same root, or a rebuild would
strand the daemon the old build started.
-}
rootHash :: FilePath -> Text
rootHash root = Text.justifyRight 16 '0' $ Text.pack $ showHex digest ""
 where
  digest :: Word64
  digest =
    foldl'
      (\hash byte -> (hash `xor` fromIntegral byte) * 0x100000001b3)
      0xcbf29ce484222325
      (ByteString.unpack $ encodeUtf8 $ Text.pack root)

{- | Where daemons keep their directories: @$XDG_RUNTIME_DIR/agda-mcp@, or
@/tmp/agda-mcp-<uid>@ with mode 0700 when that variable is unset. The directory
will exist when this returns.
-}
runtimeDirectory :: IO FilePath
runtimeDirectory = do
  runtime <- lookupEnv "XDG_RUNTIME_DIR"
  user <- getRealUserID
  let directory = runtimeDirectoryFor runtime user
  createDirectoryIfMissing True directory
  -- The runtime directory is the user's own; the fallback under /tmp is
  -- shared, so it is closed to everyone else.
  setFileMode directory 0o700
  pure directory

-- | The directory `runtimeDirectory` chooses, given @XDG_RUNTIME_DIR@'s value.
runtimeDirectoryFor :: Maybe FilePath -> UserID -> FilePath
runtimeDirectoryFor runtime user =
  case runtime of
    Just directory | not (null directory) -> directory </> "agda-mcp"
    _ -> "/tmp/agda-mcp-" <> show user

-- | The directory of a root's daemon under a runtime directory.
daemonDirectoryFor :: FilePath -> FilePath -> FilePath
daemonDirectoryFor runtime root = runtime </> Text.unpack (rootHash root)

{- | The directory of a root's daemon under this user's runtime directory. It
exists only once a client has tried to start that daemon.
-}
findDaemonDirectory :: FilePath -> IO FilePath
findDaemonDirectory root = (`daemonDirectoryFor` root) <$> runtimeDirectory

-- | The files of one daemon, all in its directory.
data Paths = Paths
  { socketPath :: FilePath
  , logPath :: FilePath
  , spawnLockPath :: FilePath
  , daemonLockPath :: FilePath
  }
  deriving (Eq, Show)

pathsIn :: FilePath -> Paths
pathsIn directory =
  Paths
    { socketPath = directory </> "socket"
    , logPath = directory </> "log"
    , spawnLockPath = directory </> "spawn.lock"
    , daemonLockPath = directory </> "daemon.lock"
    }
