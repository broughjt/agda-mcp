{-# LANGUAGE OverloadedStrings #-}

module AgdaMCP.Protocol.Client (
  TransportError (..),
  ProtocolError (..),
  call,
  stop,
  status,
  load,
  give,
  goal,
  check,
  infer,
  compute,
  caseSplit,
) where

import Autodocodec (HasCodec, parseJSONViaCodec, toJSONViaCodec)
import Control.Exception (
  Exception,
  IOException,
  displayException,
  handle,
  throwIO,
 )
import Data.Aeson (Value (Number), eitherDecodeStrict, encode)
import Data.Aeson.Types (parseEither)
import Data.ByteString.Char8 qualified as ByteString
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Text (Text)
import Data.Text qualified as Text
import JSONRPC (
  JSONRPCError (JSONRPCError),
  JSONRPCErrorInfo,
  JSONRPCMessage (..),
  JSONRPCRequest (JSONRPCRequest),
  JSONRPCResponse (JSONRPCResponse),
  RequestId (..),
  rPC_VERSION,
 )
import System.IO (Handle, hFlush, hIsEOF)
import System.IO.Error (isResourceVanishedError)

import AgdaMCP.Protocol (
  CaseSplitRequest,
  CaseSplitResponse,
  CheckRequest,
  CheckResponse,
  ComputeRequest,
  ComputeResponse,
  GiveRequest,
  GiveResponse,
  GoalRequest,
  GoalResponse,
  InferRequest,
  InferResponse,
  LoadRequest,
  LoadResponse,
  Method (..),
  StatusRequest,
  StatusResponse,
  StopRequest,
  StopResponse,
  TimedRequest,
  TimedResponse,
  methodName,
 )

data TransportError
  = -- | Reading from or writing to the connection failed.
    ConnectionFailed IOException
  | -- | The server closed the connection without responding.
    ConnectionClosed
  | -- | The server sent an invalid response according to the protocol.
    InvalidResponse Text
  deriving (Show)

instance Exception TransportError where
  displayException (ConnectionFailed exception) = displayException exception
  displayException ConnectionClosed =
    "the server closed the connection without answering"
  displayException (InvalidResponse problem) =
    "the server sent " <> Text.unpack problem

newtype ProtocolError = ProtocolError JSONRPCErrorInfo
  deriving (Show)

instance Exception ProtocolError

stop :: Handle -> StopRequest -> IO StopResponse
stop connection = call connection Stop

status :: Handle -> StatusRequest -> IO StatusResponse
status connection = call connection Status

load ::
  Handle -> TimedRequest LoadRequest -> IO (TimedResponse LoadResponse)
load connection = call connection Load

give ::
  Handle -> TimedRequest GiveRequest -> IO (TimedResponse GiveResponse)
give connection = call connection Give

goal ::
  Handle -> TimedRequest GoalRequest -> IO (TimedResponse GoalResponse)
goal connection = call connection Goal

check ::
  Handle -> TimedRequest CheckRequest -> IO (TimedResponse CheckResponse)
check connection = call connection Check

infer ::
  Handle -> TimedRequest InferRequest -> IO (TimedResponse InferResponse)
infer connection = call connection Infer

compute ::
  Handle -> TimedRequest ComputeRequest -> IO (TimedResponse ComputeResponse)
compute connection = call connection Compute

caseSplit ::
  Handle ->
  TimedRequest CaseSplitRequest ->
  IO (TimedResponse CaseSplitResponse)
caseSplit connection = call connection CaseSplit

call ::
  (HasCodec request, HasCodec response) =>
  Handle ->
  Method request response ->
  request ->
  IO response
call connection method request =
  sendRequest connection (methodName method) (toJSONViaCodec request)
    >>= either (throwIO . undecodable) pure . parseEither parseJSONViaCodec
 where
  undecodable message =
    InvalidResponse $ "a result that does not decode: " <> Text.pack message

sendRequest :: Handle -> Text -> Value -> IO Value
sendRequest connection method params = handle failed $ do
  -- We use one line per message, which is okay since the encoder escapes
  -- control characters.
  ByteString.Lazy.hPut connection $
    encode (JSONRPCRequest rPC_VERSION requestId method params) <> "\n"
  hFlush connection
  closed <- hIsEOF connection
  if closed
    then throwIO ConnectionClosed
    else do
      line <- ByteString.hGetLine connection
      case eitherDecodeStrict line of
        Left message ->
          throwIO . InvalidResponse $ "a malformed line: " <> Text.pack message
        Right (ResponseMessage (JSONRPCResponse _ answered result))
          | answered == requestId -> pure result
        Right (ErrorMessage (JSONRPCError _ _ info)) ->
          throwIO $ ProtocolError info
        Right _ ->
          throwIO $ InvalidResponse "a message that does not answer the request"
 where
  -- One request per connection, so every request can use the same ID.
  requestId = RequestId $ Number 1
  failed exception =
    throwIO $
      if isResourceVanishedError exception
        then ConnectionClosed
        else ConnectionFailed exception
