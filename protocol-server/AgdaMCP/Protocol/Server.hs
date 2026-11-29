{-# LANGUAGE OverloadedStrings #-}

module AgdaMCP.Protocol.Server (
  Handler,
  serve,
) where

import Autodocodec (parseJSONViaCodec, toJSONViaCodec)
import Control.Concurrent (forkIOWithUnmask)
import Control.Concurrent.Async (cancel, link, race, withAsync)
import Control.Concurrent.STM (
  atomically,
  check,
  modifyTVar',
  newTVarIO,
  readTVar,
 )
import Control.Exception (
  IOException,
  SomeAsyncException,
  SomeException (..),
  catch,
  displayException,
  finally,
  fromException,
  mask_,
  throwIO,
  try,
 )
import Control.Monad (forever, unless, void)
import Data.Aeson (
  Result (..),
  ToJSON,
  Value (Null),
  eitherDecodeStrict,
  encode,
  fromJSON,
  object,
 )
import Data.Aeson.Types (parseEither)
import Data.ByteString.Char8 qualified as ByteString
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import JSONRPC (
  JSONRPCError (JSONRPCError),
  JSONRPCErrorInfo (JSONRPCErrorInfo),
  JSONRPCMessage (..),
  JSONRPCRequest (JSONRPCRequest),
  JSONRPCResponse (JSONRPCResponse),
  RequestId (..),
  rPC_VERSION,
 )
import JSONRPC qualified
import Network.Socket (
  Socket,
  accept,
  socketToHandle,
 )
import System.IO (Handle, IOMode (ReadWriteMode), hClose, hFlush, hIsEOF)
import System.Timeout (timeout)

import AgdaMCP.Protocol (
  Method,
  SomeMethod (..),
  methodName,
  methods,
 )

type Handler =
  forall request response. Method request response -> request -> IO response

{- | Serve on a listening socket until the @shutdown@ action returns, then
drain the connections already queued and wait for each connection to respond.
The @shutdown@ action must make the socket unreachable (unlink it) before it
returns, so that the drained queue is final.
-}
serve :: Socket -> Handler -> IO () -> IO ()
serve listener handler waitForShutdown = do
  -- We keep track of the number of requests currently in flight so we use it to
  -- check that all in-flight requests have been handled during graceful
  -- shutdown.
  inFlight <- newTVarIO (0 :: Int)
  -- We count in the acceptor, not in the connection's thread, and mask so that
  -- a cancel or timeout lands only while `accept` is waiting, and not between
  -- accepting, counting, or forking. Shutdown therefore never sees a connection
  -- that has been accepted but not yet counted.
  let acceptOne = mask_ $ do
        (connection, _) <- accept listener
        atomically $ modifyTVar' inFlight (+ 1)
        void $ forkIOWithUnmask $ \unmask ->
          unmask (serveConnection handler connection)
            `finally` atomically (modifyTVar' inFlight (subtract 1))
      -- The connections queued before the socket became unreachable. None
      -- can arrive after, so an accept that waits has found the queue empty.
      drainBacklog =
        timeout 100000 acceptOne >>= maybe (pure ()) (const drainBacklog)
  withAsync (forever acceptOne) $ \acceptor -> do
    link acceptor
    waitForShutdown
    cancel acceptor
    drainBacklog
    atomically $ readTVar inFlight >>= check . (== 0)

serveConnection :: Handler -> Socket -> IO ()
serveConnection handler connection = do
  handle_ <- socketToHandle connection ReadWriteMode
  (exchange handle_ `catch` clientGone)
    `finally` void (try (hClose handle_) :: IO (Either IOException ()))
 where
  exchange :: Handle -> IO ()
  exchange handle_ = do
    closed <- hIsEOF handle_
    unless closed $ do
      line <- ByteString.hGetLine handle_
      case eitherDecodeStrict line of
        Left _ ->
          refuse handle_ $
            JSONRPCErrorInfo JSONRPC.pARSE_ERROR "the line is not JSON" Nothing
        Right value -> case fromJSON value of
          Success
            (RequestMessage (JSONRPCRequest version requestId methodName' parameters))
              | version == rPC_VERSION ->
                  -- If a client sends EOF before it has received the response,
                  -- we cancel the handler so that a client that is interrupted
                  -- can act as cancellation for that request.
                  race (hIsEOF handle_) (respond methodName' parameters)
                    >>= either
                      (const $ pure ())
                      ( either
                          (send handle_ . JSONRPCError rPC_VERSION requestId)
                          (send handle_ . JSONRPCResponse rPC_VERSION requestId)
                      )
          -- We ignore notifications
          Success (NotificationMessage _) -> pure ()
          _ ->
            refuse handle_ $
              JSONRPCErrorInfo
                JSONRPC.iNVALID_REQUEST
                "the line is not a JSON-RPC 2.0 request"
                Nothing

  respond :: Text -> Value -> IO (Either JSONRPCErrorInfo Value)
  respond methodName' parameters =
    case Map.lookup methodName' methodsByName of
      Nothing ->
        pure . Left $
          JSONRPCErrorInfo
            JSONRPC.mETHOD_NOT_FOUND
            ("unknown method " <> methodName')
            Nothing
      Just (SomeMethod method) ->
        -- JSON-RPC lets a request leave its parameters out.
        let parameters' = case parameters of
              Null -> object []
              _ -> parameters
         in case parseEither parseJSONViaCodec parameters' of
              Left message ->
                pure . Left $
                  JSONRPCErrorInfo JSONRPC.iNVALID_PARAMS (Text.pack message) Nothing
              Right request ->
                try (toJSONViaCodec <$> handler method request)
                  >>= either internalError (pure . Right)

  refuse :: Handle -> JSONRPCErrorInfo -> IO ()
  refuse handle_ = send handle_ . JSONRPCError rPC_VERSION (RequestId Null)

  internalError :: SomeException -> IO (Either JSONRPCErrorInfo Value)
  internalError exception@(SomeException inner) = case fromException exception of
    Just (_ :: SomeAsyncException) -> throwIO exception
    Nothing ->
      pure . Left $
        JSONRPCErrorInfo
          JSONRPC.iNTERNAL_ERROR
          (Text.pack $ displayException inner)
          Nothing

  -- If the client leaves before we can respond, screw em'
  clientGone :: IOException -> IO ()
  clientGone = const $ pure ()

methodsByName :: Map Text SomeMethod
methodsByName =
  Map.fromList
    [(methodName method, some) | some@(SomeMethod method) <- methods]

send :: (ToJSON a) => Handle -> a -> IO ()
send handle_ message = do
  ByteString.Lazy.hPut handle_ $ encode message <> "\n"
  hFlush handle_
