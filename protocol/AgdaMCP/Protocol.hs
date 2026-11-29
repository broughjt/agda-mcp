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
  InferRequest (..),
  InferResponse (..),
  CaseSplitRequest (..),
  CaseSplitResponse (..),
  TimedRequest (..),
  TimedResponse (..),
  Tool (..),
  loadTool,
  giveTool,
  goalTool,
  checkTool,
  inferTool,
  caseSplitTool,
  timeoutHelp,
  defaultTimeout,
  loadPathHelp,
  loadArgumentsHelp,
  loadIdHelp,
  goalHelp,
  giveExpressionHelp,
  checkExpressionHelp,
  inferExpressionHelp,
  normalizationHelp,
  defaultNormalization,
  renderNormalization,
  parseNormalization,
  parseGoalId,
  parseLoadId,
  parseVariable,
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
  CaseSplitRequest (..),
  CaseSplitResponse (..),
  CheckRequest (..),
  CheckResponse (..),
  GiveItem (..),
  GiveItemAction (..),
  GiveRequest (..),
  GiveResponse (..),
  GoalRequest (..),
  GoalResponse (..),
  InferRequest (..),
  InferResponse (..),
  LoadId (..),
  LoadReport (..),
  LoadRequest (..),
  LoadResponse (..),
  TimedRequest (..),
  TimedResponse (..),
  Tool (..),
  caseSplitTool,
  checkExpressionHelp,
  checkTool,
  defaultNormalization,
  defaultTimeout,
  giveExpressionHelp,
  giveTool,
  goalHelp,
  goalTool,
  inferExpressionHelp,
  inferTool,
  loadArgumentsHelp,
  loadIdHelp,
  loadPathHelp,
  loadTool,
  normalizationHelp,
  parseGoalId,
  parseLoadId,
  parseNormalization,
  parseVariable,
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
  Infer :: Method (TimedRequest InferRequest) (TimedResponse InferResponse)
  CaseSplit ::
    Method (TimedRequest CaseSplitRequest) (TimedResponse CaseSplitResponse)

methodName :: Method request response -> Text
methodName Stop = "stop"
methodName Status = "status"
methodName Load = "load"
methodName Give = "give"
methodName Goal = "goal"
methodName Check = "check"
methodName Infer = "infer"
methodName CaseSplit = "case-split"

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
  , SomeMethod Infer
  , SomeMethod CaseSplit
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
