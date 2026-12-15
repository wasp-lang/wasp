module Wasp.Reporter
  ( Reporter (..),
    runTaskWithStatusReport,
  )
where

import Control.Exception (SomeAsyncException, fromException)
import Control.Monad.Catch (ExitCase (..), MonadMask, generalBracket)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Maybe (isJust)
import Wasp.Message qualified as Msg

-- | How Wasp says things to the user.
newtype Reporter = Reporter
  { send :: Msg.Message -> IO ()
  }

-- | Runs a step of work and tells the user how it goes. It takes the text to
-- show while the step runs, the text to show once it succeeds, and the text to
-- show if it fails. A failed step is one that throws, in @m@ or as an
-- exception. Its error passes on unchanged.
runTaskWithStatusReport :: (MonadIO m, MonadMask m) => Reporter -> String -> String -> String -> m a -> m a
runTaskWithStatusReport reporter runningText successText failedText task =
  fst
    <$> generalBracket
      (liftIO $ reporter.send $ Msg.TaskStarted runningText)
      (\_ taskExitCase -> liftIO $ reportTaskEnd taskExitCase)
      (const task)
  where
    reportTaskEnd :: ExitCase a -> IO ()
    reportTaskEnd = \case
      ExitCaseSuccess _ -> reporter.send $ Msg.TaskSucceeded successText
      ExitCaseException exception
        -- The task didn't fail, it was stopped from the outside (e.g. Ctrl+C).
        | isJust (fromException exception :: Maybe SomeAsyncException) -> reporter.send Msg.TaskInterrupted
      _failed -> reporter.send $ Msg.TaskFailed failedText
