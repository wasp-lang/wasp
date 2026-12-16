module Wasp.Reporter
  ( Reporter (..),
    runTaskWithStatusReport,
    TaskEnd (..),
    runTaskWithFixedTexts,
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
-- show while the step runs, a function that says how the step ended from what
-- it returned, and the text to show if the step throws (in @m@ or as an
-- exception). The error of a step that throws passes on unchanged.
runTaskWithStatusReport :: (MonadIO m, MonadMask m) => Reporter -> String -> (a -> TaskEnd) -> String -> m a -> m a
runTaskWithStatusReport reporter runningText describeTaskEnd failedText task =
  fst
    <$> generalBracket
      (liftIO $ reporter.send $ Msg.TaskStarted runningText)
      (\_ taskExitCase -> liftIO $ reportTaskEnd taskExitCase)
      (const task)
  where
    reportTaskEnd = \case
      ExitCaseSuccess taskResult -> case describeTaskEnd taskResult of
        TaskSucceeded successText -> reporter.send $ Msg.TaskSucceeded successText
        TaskFailed resultFailedText -> reporter.send $ Msg.TaskFailed resultFailedText
      ExitCaseException exception
        -- The task didn't fail, it was stopped from the outside (e.g. Ctrl+C).
        | isJust (fromException exception :: Maybe SomeAsyncException) -> reporter.send Msg.TaskInterrupted
      _failed -> reporter.send $ Msg.TaskFailed failedText

-- | How a task ended, with the text to show for it.
data TaskEnd = TaskSucceeded String | TaskFailed String

-- | Runs a task that succeeds whenever it doesn't throw, so the text for its
-- success is known upfront.
runTaskWithFixedTexts :: (MonadIO m, MonadMask m) => Reporter -> String -> String -> String -> m a -> m a
runTaskWithFixedTexts reporter runningText successText =
  runTaskWithStatusReport reporter runningText (const $ TaskSucceeded successText)
