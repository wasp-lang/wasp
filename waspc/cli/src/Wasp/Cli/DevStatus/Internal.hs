module Wasp.Cli.DevStatus.Internal
  ( DevStatus (..),
    GeneratedAppStatus (..),
    DevStatusEvent (..),
    DevStatusReporter (..),
    withDevStatusReporting,
    -- Exported for tests
    makeInitialDevStatus,
    applyEvent,
  )
where

import Control.Concurrent.MVar (modifyMVar, modifyMVar_, newMVar)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Wasp.Cli.Util.Claimable (Claimable (..), claim, latest)
import Wasp.Project.Common (CompileError, CompileWarning)

-- | State of a running `wasp dev` session.
newtype DevStatus = DevStatus
  { generatedApp :: GeneratedAppStatus
  }
  deriving (Show, Eq)

data GeneratedAppStatus
  = Compiling
  | UpToDate [CompileWarning]
  | CompilationFailed [CompileWarning] [CompileError]
  deriving (Show, Eq)

data DevStatusEvent
  = CompileStarted
  | CompileSucceeded [CompileWarning]
  | CompileFailed [CompileWarning] [CompileError]
  deriving (Show, Eq)

data DevStatusReporter = DevStatusReporter
  { recordEvent :: DevStatusEvent -> IO (),
    claimDevStatus :: IO (Maybe DevStatus)
  }

withDevStatusReporting :: (MonadIO m) => (DevStatusReporter -> m a) -> m a
withDevStatusReporting action = do
  devStatusMVar <- liftIO $ newMVar $ Claimed makeInitialDevStatus
  action
    DevStatusReporter
      { recordEvent = \event ->
          modifyMVar_ devStatusMVar $ return . applyEvent event,
        claimDevStatus = modifyMVar devStatusMVar (return . claim)
      }

makeInitialDevStatus :: DevStatus
makeInitialDevStatus =
  DevStatus
    { generatedApp = Compiling
    }

applyEvent :: DevStatusEvent -> Claimable DevStatus -> Claimable DevStatus
applyEvent = \case
  CompileStarted ->
    keepClaimState $ \devStatus -> devStatus {generatedApp = Compiling}
  CompileSucceeded warnings ->
    markUnclaimed $ \devStatus -> devStatus {generatedApp = UpToDate warnings}
  CompileFailed warnings errors ->
    markUnclaimed $ \devStatus -> devStatus {generatedApp = CompilationFailed warnings errors}
  where
    keepClaimState = fmap
    markUnclaimed f = Unclaimed . f . latest
