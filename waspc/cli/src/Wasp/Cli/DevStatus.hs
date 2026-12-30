module Wasp.Cli.DevStatus
  ( DevStatus (..),
    CompilationStatus (..),
    DevStatusEvent (..),
    DevStatusReporter (..),
    withDevStatusReporting,
  )
where

import Control.Concurrent.MVar (modifyMVar, modifyMVar_, newMVar)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Wasp.Cli.Util.Claimable (Claimable (..), claim, latest)
import Wasp.Project.Common (CompileError, CompileWarning)

-- | State of a running `wasp dev` session.
newtype DevStatus = DevStatus
  { compilation :: CompilationStatus
  }
  deriving (Show, Eq)

data CompilationStatus
  = Compiling
  | CompilationUpToDate [CompileWarning]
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
      { recordEvent = recordEvent devStatusMVar,
        claimDevStatus = claimDevStatus devStatusMVar
      }
  where
    recordEvent devStatusMVar event =
      modifyMVar_ devStatusMVar $ return . applyEvent event

    claimDevStatus devStatusMVar =
      modifyMVar devStatusMVar (return . claim)

makeInitialDevStatus :: DevStatus
makeInitialDevStatus =
  DevStatus
    { compilation = Compiling
    }

applyEvent :: DevStatusEvent -> Claimable DevStatus -> Claimable DevStatus
applyEvent = \case
  CompileStarted ->
    keepClaimState $ \devStatus -> devStatus {compilation = Compiling}
  CompileSucceeded warnings ->
    markUnclaimed $ \devStatus -> devStatus {compilation = CompilationUpToDate warnings}
  CompileFailed warnings errors ->
    markUnclaimed $ \devStatus -> devStatus {compilation = CompilationFailed warnings errors}
  where
    keepClaimState = fmap
    markUnclaimed f = Unclaimed . f . latest
