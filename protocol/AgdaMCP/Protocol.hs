{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}

module AgdaMCP.Protocol (
  Method (..),
  methodName,
  SomeMethod (..),
  methods,
  StopRequest (..),
  StopResponse (..),
  StatusRequest (..),
  StatusResponse (..),
  CounterGetRequest (..),
  CounterGetResponse (..),
  CounterIncrementRequest (..),
  CounterIncrementResponse (..),
  LoadRequest (..),
  LoadResponse (..),
  LoadReport (..),
  LoadId (..),
  renderCounterGetResponse,
  renderCounterIncrementResponse,
) where

import Autodocodec (
  HasCodec (..),
  object,
  requiredField,
  (.=),
 )
import Data.Text (Text)

import AgdaMCP.Protocol.Tools (
  CounterGetRequest (..),
  CounterGetResponse (..),
  CounterIncrementRequest (..),
  CounterIncrementResponse (..),
  LoadId (..),
  LoadReport (..),
  LoadRequest (..),
  LoadResponse (..),
  renderCounterGetResponse,
  renderCounterIncrementResponse,
 )

data Method request response where
  Stop :: Method StopRequest StopResponse
  Status :: Method StatusRequest StatusResponse
  CounterGet :: Method CounterGetRequest CounterGetResponse
  CounterIncrement :: Method CounterIncrementRequest CounterIncrementResponse

methodName :: Method request response -> Text
methodName Stop = "stop"
methodName Status = "status"
methodName CounterGet = "counter/get"
methodName CounterIncrement = "counter/increment"

data SomeMethod where
  SomeMethod ::
    (HasCodec request, HasCodec response) =>
    Method request response ->
    SomeMethod

methods :: [SomeMethod]
methods =
  [ SomeMethod Stop
  , SomeMethod Status
  , SomeMethod CounterGet
  , SomeMethod CounterIncrement
  ]

data StopRequest = StopRequest
  deriving (Eq, Show)

data StopResponse = StopResponse
  deriving (Eq, Show)

data StatusRequest = StatusRequest
  deriving (Eq, Show)

data StatusResponse = StatusResponse
  { statusRoot :: FilePath
  , statusPid :: Int
  }
  deriving (Eq, Show)

instance HasCodec StopRequest where
  codec = object "StopRequest" $ pure StopRequest

instance HasCodec StopResponse where
  codec = object "StopResponse" $ pure StopResponse

instance HasCodec StatusRequest where
  codec = object "StatusRequest" $ pure StatusRequest

instance HasCodec StatusResponse where
  codec =
    object "StatusResponse" $
      StatusResponse
        <$> requiredField "root" "The daemon's project root."
          .= statusRoot
        <*> requiredField "pid" "The daemon's process ID." .= statusPid
