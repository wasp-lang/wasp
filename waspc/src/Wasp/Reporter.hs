module Wasp.Reporter
  ( Reporter (..),
    runTaskWithStatusReport,
    runTaskWithEndDescription,
    TaskEnd (..),
  )
where

import Control.Exception (SomeAsyncException, SomeException, fromException)
import Control.Monad.Catch (ExitCase (..), MonadMask, generalBracket)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Maybe (isJust)
import Wasp.Message qualified as Msg
import Wasp.Util (isBlank)

-- | How Wasp says things to the user.
newtype Reporter = Reporter
  { send :: Msg.Message -> IO ()
  }

-- | Runs a step of work and tells the user how it goes. It takes the text
-- that says what the step does (e.g. "Building the SDK"), and shows it when
-- the step starts and again when it succeeds or fails. A step fails when it
-- throws an exception or ends with an error of its own (e.g. through
-- @throwError@). Its error passes on unchanged. A step that is stopped from
-- the outside (e.g. Ctrl+C) shows no end line.
runTaskWithStatusReport :: (MonadIO m, MonadMask m) => Reporter -> String -> m a -> m a
runTaskWithStatusReport reporter taskText = runTaskWithEndDescription reporter taskText (const $ TaskSucceeded "")

-- | Like 'runTaskWithStatusReport', for a task whose result says how it ended.
-- The details it gives go on the end line, after the task's text (e.g.
-- "Compiling wasp project: 2 warnings").
runTaskWithEndDescription :: forall m a. (MonadIO m, MonadMask m) => Reporter -> String -> (a -> TaskEnd) -> m a -> m a
runTaskWithEndDescription reporter taskText describeTaskEnd task =
  fst
    <$> generalBracket
      (liftIO $ sendTaskMessage Msg.TaskStarted)
      (\_ taskExitCase -> liftIO $ reportTaskEnd taskExitCase)
      (const task)
  where
    -- Only picks the end line. The exception or error itself still passes on.
    reportTaskEnd :: ExitCase a -> IO ()
    reportTaskEnd = \case
      ExitCaseSuccess taskResult -> case describeTaskEnd taskResult of
        TaskSucceeded details -> sendTaskMessageWithDetails Msg.TaskSucceeded details
        TaskFailed details -> sendTaskMessageWithDetails Msg.TaskFailed details
      ExitCaseException exception | wasInterrupted exception -> reporter.send $ Msg.Task Msg.TaskInterrupted
      ExitCaseException _ -> sendTaskMessage Msg.TaskFailed
      ExitCaseAbort -> sendTaskMessage Msg.TaskFailed

    sendTaskMessage :: (String -> Msg.TaskMessage) -> IO ()
    sendTaskMessage makeTaskMessage = sendTaskMessageWithDetails makeTaskMessage ""

    sendTaskMessageWithDetails :: (String -> Msg.TaskMessage) -> String -> IO ()
    sendTaskMessageWithDetails makeTaskMessage details = reporter.send $ Msg.Task $ makeTaskMessage $ taskText `withDetails` details

    -- An async exception stops the task from the outside (e.g. Ctrl+C).
    wasInterrupted :: SomeException -> Bool
    wasInterrupted exception = isJust (fromException exception :: Maybe SomeAsyncException)

-- | How a task ended, with the details to show for it. They can be empty.
data TaskEnd = TaskSucceeded String | TaskFailed String

withDetails :: String -> String -> String
withDetails text details
  | isBlank details = text
  | otherwise = text ++ ": " ++ details
