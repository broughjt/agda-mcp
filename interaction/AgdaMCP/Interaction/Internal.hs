{-# LANGUAGE CPP #-}

module AgdaMCP.Interaction.Internal (
  InteractionState (..),
  InteractionM,
  SourceHash (..),
  newInteractionState,
  runCommandM,
  runCommandMWithLoadedFile,
  catchTCErr,
) where

import Agda.Compiler.Backend (parseBackendOptions)
import Agda.Interaction.Base (
  CommandQueue (..),
  CommandState (..),
  initCommandState,
 )
import Agda.Interaction.Command (CommandM)
import Agda.Interaction.Options (
  CommandLineOptions (..),
  defaultOptions,
  runOptM,
 )
import Agda.Setup (setup)
import Agda.TypeChecking.Monad (
  TCErr (..),
  TCState (..),
  initEnv,
  initStateIO,
  runTCM,
  setInteractionOutputCallback,
 )
#if MIN_VERSION_Agda(2,9,0)
import Agda.TypeChecking.Monad (PersistentTCState (..))
import Agda.Utils.Atomic (newAtomic, readAtomic)
#endif
import Agda.Utils.Hash (Hash)
import Control.Concurrent.STM (newTChanIO, newTVarIO)
import Control.Monad.Error.Class (catchError, throwError)
import Control.Monad.State qualified as Lazy (runStateT)
import Control.Monad.State.Strict (StateT (..), gets)
import Data.Text (Text)
import Data.Text qualified as Text

import AgdaMCP.Model (NoLoadedFile (..))

{- | The state which comprises an Agda session (`TCState` and `CommandState`).

The constructor is deliberately hidden to ensure that callers cannot manipulate
Agda state outside of calling the command wrappers exposed here
(e.g. `AgdaMCP.Interaction.Commands.Load.load`, `AgdaMCP.Interaction.Commands.Give.give`,
`AgdaMCP.Interaction.Commands.MakeCase.makeCase`, etc.).
-}
data InteractionState = InteractionState TCState CommandState

type InteractionM = StateT InteractionState IO

-- | The hash Agda computes of a source file's text (@iSourceHash@).
newtype SourceHash = SourceHash Hash
  deriving (Eq, Show)

{- | Start a session whose every load begins from the given Agda command-line
arguments. @Left@ is Agda's complaint about arguments it does not accept.
-}
newInteractionState :: [Text] -> IO (Either Text InteractionState)
newInteractionState arguments =
  -- Parsed the way @cmd_load'@ parses a load's own arguments
  -- (InteractionTop.hs).
  case fst $
    runOptM $
      parseBackendOptions [] (map Text.unpack arguments) defaultOptions of
    Left problem -> pure $ Left $ Text.pack problem
    Right (_, options) -> Right <$> newInteractionStateWith options

newInteractionStateWith :: CommandLineOptions -> IO InteractionState
newInteractionStateWith options = do
  -- Agda has a collection of embedded data files that include the
  -- @Agda.Builtin@ modules, and it needs those to be present for it to
  -- work. The @setup@ function finds the appropriate data directory and writes
  -- them out. Agda calls this in @main@. Since we are calling Agda as a
  -- library, we have to do it ourselves here.
  setup False
  -- The queue is inert--nothing ever uses it. We just need to pass it because
  -- @CommandState@ has a @commandQueue@ field which needs to be
  -- initialized. Normally, Agda runs in a separate thread and receives commands
  -- over a channel, but we deliberately avoid that here.
  queue <- CommandQueue <$> newTChanIO <*> newTVarIO Nothing
  tcState <- initStateIO
  -- Agda's default output callback prints running info to stdout and treats
  -- every other response as impossible, so replace it with one that ignores
  -- responses.
  ((), tcState') <-
    runTCM initEnv tcState $ setInteractionOutputCallback $ const $ pure ()
  -- Clear @optAbsoluteIncludePaths@ the same way that @repl@ does
  -- (AgdaTop.hs). As far as I understand, clearing this causes library
  -- resolution to run for new loads and prevents the use of stale absolute
  -- paths.
  let commandState =
        (initCommandState queue)
          { optionsOnReload = options {optAbsoluteIncludePaths = []}
          }
  pure $ InteractionState tcState' commandState

runCommandM :: CommandM a -> InteractionM a
runCommandM action =
  -- The tricky part is that @TCM@ is actually not a state monad, but instead
  -- uses an @IORef TCState@. The @runTCM@ form creates a new @IORef@ in each
  -- call so that we can treat the state as a value outside that scope.
  StateT $ \(InteractionState tcState commandState) -> do
    tcState0 <- copySession tcState
    ((result, commandState'), tcState') <-
      runTCM initEnv tcState0 $ Lazy.runStateT action commandState
    pure (result, InteractionState tcState' commandState')

-- Since Agda 2.9.0 the session state is a mutable variable shared by every copy
-- of a @TCState@, so each command runs on a fresh copy of it, keeping the state
-- it ran from unchanged.
copySession :: TCState -> IO TCState
#if MIN_VERSION_Agda(2,9,0)
copySession tcState = do
  let persistent = stPersistentState tcState
  session <- newAtomic =<< readAtomic (stPersistentSession persistent)
  pure tcState {stPersistentState = persistent {stPersistentSession = session}}
#else
copySession = pure
#endif

-- During @runInteraction@, the file path passed in the request is checked
-- against the current file (@theCurrentFile@). If they disagree or there is no
-- current file, @cmd_load'@ is called to make the file at the given path the
-- currently loaded file. We avoid loading files automatically in those cases
-- because our wrappers for the non-load commands have the file implicit.
-- However, we want to avoid weird cases where a load fails but subsequent calls
-- to goal or metas continue to reference the previous successful
-- load. Therefore, all the wrappers for non-@independent@ commands return
-- @Either NoLoadedFile _@ to distinguish this case.
runCommandMWithLoadedFile :: CommandM a -> InteractionM (Either NoLoadedFile a)
runCommandMWithLoadedFile action =
  gets (\(InteractionState _ commandState) -> theCurrentFile commandState)
    >>= maybe (pure $ Left NoLoadedFile) (const $ Right <$> runCommandM action)

-- @PatternErr@ is exempt, since it is used for an Agda-internal backtracking
-- control flow mechanism. One of these escaping would be a bug in Agda code,
-- which we should treat as a bug in our code and die loudly.
catchTCErr :: CommandM a -> (TCErr -> CommandM a) -> CommandM a
catchTCErr action handler = action `catchError` handler'
 where
  handler' e@PatternErr {} = throwError e
  handler' e = handler e
