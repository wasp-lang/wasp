module Wasp.Reporter
  ( Reporter (..),
    runTaskWithStatusReport,
  )
where

import Control.Exception (SomeAsyncException, SomeException, fromException)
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
-- the step starts and again when it succeeds or fails. A step fails when it
-- throws an exception or ends with an error of its own (e.g. through
-- @throwError@). Its error passes on unchanged. A step that is stopped from
-- the outside (e.g. Ctrl+C) shows no end line.
runTaskWithStatusReport :: (MonadIO m, MonadMask m) => Reporter -> String -> m a -> m a
runTaskWithStatusReport reporter taskText task =
  fst
    <$> generalBracket
      (liftIO $ sendTaskMessage Msg.TaskStarted)
      (\_ taskExitCase -> liftIO $ reportTaskEnd taskExitCase)
      (const task)
  where
    -- Only picks the end line. The exception or error itself still passes on.
    reportTaskEnd :: ExitCase a -> IO ()
    reportTaskEnd = \case
      ExitCaseSuccess _ -> sendTaskMessage Msg.TaskSucceeded
      -- The task didn't fail, it was stopped from the outside (e.g. Ctrl+C).
      ExitCaseException exception | isAsyncException exception -> return ()
      ExitCaseException _ -> sendTaskMessage Msg.TaskFailed
      ExitCaseAbort -> sendTaskMessage Msg.TaskFailed

    sendTaskMessage :: (String -> Msg.TaskMessage) -> IO ()
    sendTaskMessage makeTaskMessage = reporter.send $ Msg.Task $ makeTaskMessage taskText

    isAsyncException :: SomeException -> Bool
    isAsyncException exception = isJust (fromException exception :: Maybe SomeAsyncException)
