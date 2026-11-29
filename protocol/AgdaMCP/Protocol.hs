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
  LoadRequest (..),
  LoadResponse (..),
  LoadReport (..),
  LoadId (..),
  GiveRequest (..),
  GiveItem (..),
  GiveItemAction (..),
  GiveResponse (..),
  GoalRequest (..),
  GoalResponse (..),
  CheckRequest (..),
  CheckResponse (..),
  TimedRequest (..),
  TimedResponse (..),
  Tool (..),
  loadTool,
  giveTool,
  goalTool,
  checkTool,
  timeoutHelp,
  defaultTimeout,
  loadPathHelp,
  loadArgumentsHelp,
  loadIdHelp,
  goalHelp,
  giveExpressionHelp,
  checkExpressionHelp,
  normalizationHelp,
  defaultNormalization,
  renderNormalization,
  parseNormalization,
  parseGoalId,
  parseLoadId,
  codecSchema,
) where

import Autodocodec (
  HasCodec (..),
  object,
  requiredField,
  (.=),
 )
import Data.Text (Text)

import AgdaMCP.Protocol.Tools (
  CheckRequest (..),
  CheckResponse (..),
  GiveItem (..),
  GiveItemAction (..),
  GiveRequest (..),
  GiveResponse (..),
  GoalRequest (..),
  GoalResponse (..),
  LoadId (..),
  LoadReport (..),
  LoadRequest (..),
  LoadResponse (..),
  TimedRequest (..),
  TimedResponse (..),
  Tool (..),
  checkExpressionHelp,
  checkTool,
  defaultNormalization,
  defaultTimeout,
  giveExpressionHelp,
  giveTool,
  goalHelp,
  goalTool,
  loadArgumentsHelp,
  loadIdHelp,
  loadPathHelp,
  loadTool,
  normalizationHelp,
  parseGoalId,
  parseLoadId,
  parseNormalization,
  renderNormalization,
  timeoutHelp,
 )
import AgdaMCP.Protocol.Tools.Schema (codecSchema)

data Method request response where
  Stop :: Method StopRequest StopResponse
  Status :: Method StatusRequest StatusResponse
  Load :: Method (TimedRequest LoadRequest) (TimedResponse LoadResponse)
  Give :: Method (TimedRequest GiveRequest) (TimedResponse GiveResponse)
  Goal :: Method (TimedRequest GoalRequest) (TimedResponse GoalResponse)
  Check :: Method (TimedRequest CheckRequest) (TimedResponse CheckResponse)

methodName :: Method request response -> Text
methodName Stop = "stop"
methodName Status = "status"
methodName Load = "load"
methodName Give = "give"
methodName Goal = "goal"
methodName Check = "check"

data SomeMethod where
  SomeMethod ::
    (HasCodec request, HasCodec response) =>
    Method request response ->
    SomeMethod

methods :: [SomeMethod]
methods =
  [ SomeMethod Stop
  , SomeMethod Status
  , SomeMethod Load
  , SomeMethod Give
  , SomeMethod Goal
  , SomeMethod Check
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
