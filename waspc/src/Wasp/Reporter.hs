module Wasp.Reporter
  ( Reporter (..),
    runTaskWithStatusReport,
    runTaskWithEndText,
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
runTaskWithStatusReport reporter taskText = runTaskAndSendAtEnd reporter taskText (Msg.Done taskText)

-- | Like 'runTaskWithStatusReport', for a step that has more to say when it
-- succeeds than that it's done (e.g. where its result ended up). It takes that
-- text too.
runTaskWithEndText :: (MonadIO m, MonadMask m) => Reporter -> String -> String -> m a -> m a
runTaskWithEndText reporter taskText endText = runTaskAndSendAtEnd reporter taskText (Msg.Success endText)

runTaskAndSendAtEnd :: (MonadIO m, MonadMask m) => Reporter -> String -> Msg.Message -> m a -> m a
runTaskAndSendAtEnd reporter taskText successMessage task =
  fst
    <$> generalBracket
      (liftIO $ reporter.send $ Msg.Start taskText)
      (\_ taskExitCase -> liftIO $ reportTaskEnd taskExitCase)
      (const task)
  where
    reportTaskEnd :: ExitCase a -> IO ()
    reportTaskEnd = \case
      ExitCaseSuccess _ -> reporter.send successMessage
      ExitCaseException exception
        -- The task didn't fail, it was stopped from the outside (e.g. Ctrl+C).
        | isJust (fromException exception :: Maybe SomeAsyncException) -> return ()
      _failed -> reporter.send $ Msg.TaskFailed taskText
