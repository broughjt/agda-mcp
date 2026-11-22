-- | What each tool does, apart from any executable that offers it.
module AgdaMCP.Tools (
  counterGet,
  counterIncrement,
) where

import Data.IORef (IORef, atomicModifyIORef', readIORef)

import AgdaMCP.Protocol.Tools (
  CounterGetRequest (..),
  CounterGetResponse (..),
  CounterIncrementRequest (..),
  CounterIncrementResponse (..),
 )

counterGet :: IORef Int -> CounterGetRequest -> IO CounterGetResponse
counterGet counter CounterGetRequest = CounterGetResponse <$> readIORef counter

counterIncrement ::
  IORef Int -> CounterIncrementRequest -> IO CounterIncrementResponse
counterIncrement counter request =
  CounterIncrementResponse
    <$> atomicModifyIORef'
      counter
      (\current -> let new = current + incrementBy request in (new, new))
