module Wasp.Reporter
  ( Reporter (..),
    runTaskWithStatusReport,
    runTaskWithEndDescription,
    TaskEnd (..),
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

-- | Runs a step of work and tells the user how it goes. It takes the text
-- that says what the step does (e.g. "Building the SDK"), and shows it when
-- the step starts and again when it succeeds or fails. A failed step is one
-- that throws, in @m@ or as an exception. Its error passes on unchanged.
runTaskWithStatusReport :: (MonadIO m, MonadMask m) => Reporter -> String -> m a -> m a
runTaskWithStatusReport reporter taskText = runTaskWithEndDescription reporter taskText (const $ TaskSucceeded "")

-- | Like 'runTaskWithStatusReport', for a task whose result says how it ended.
-- The details it gives go on the end line, after the task's text (e.g.
-- "Compiling wasp project: 2 warnings").
runTaskWithEndDescription :: forall m a. (MonadIO m, MonadMask m) => Reporter -> String -> (a -> TaskEnd) -> m a -> m a
runTaskWithEndDescription reporter taskText describeTaskEnd task =
  fst
    <$> generalBracket
      (liftIO $ reporter.send $ Msg.Task $ Msg.TaskStarted taskText)
      (\_ taskExitCase -> liftIO $ reportTaskEnd taskExitCase)
      (const task)
  where
    reportTaskEnd :: ExitCase a -> IO ()
    reportTaskEnd = \case
      ExitCaseSuccess taskResult -> case describeTaskEnd taskResult of
        TaskSucceeded details -> reporter.send $ Msg.Task $ Msg.TaskSucceeded $ taskText `withDetails` details
        TaskFailed details -> reporter.send $ Msg.Task $ Msg.TaskFailed $ taskText `withDetails` details
      ExitCaseException exception
        -- The task didn't fail, it was stopped from the outside (e.g. Ctrl+C).
        | isJust (fromException exception :: Maybe SomeAsyncException) -> reporter.send $ Msg.Task Msg.TaskInterrupted
      _failed -> reporter.send $ Msg.Task $ Msg.TaskFailed taskText

-- | How a task ended, with the details to show for it. They can be empty.
data TaskEnd = TaskSucceeded String | TaskFailed String

withDetails :: String -> String -> String
withDetails text "" = text
withDetails text details = text ++ ": " ++ details
