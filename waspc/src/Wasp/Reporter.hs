module Wasp.Reporter
  ( Reporter (..),
    runTaskWithStatusReport,
    runTaskWithEndText,
  )
where

import Control.Monad.IO.Class (MonadIO, liftIO)
import Wasp.Message qualified as Msg

-- | How Wasp says things to the user.
newtype Reporter = Reporter
  { send :: Msg.Message -> IO ()
  }

-- | Runs a step of work and tells the user how it goes. It takes the text
-- that says what the step does (e.g. "Building the SDK"), and shows it when
-- the step starts and again when it succeeds. A step that fails says nothing
-- of its own, and its error passes on unchanged.
runTaskWithStatusReport :: (MonadIO m) => Reporter -> String -> m a -> m a
runTaskWithStatusReport reporter taskText = runTaskWithEndText reporter taskText ("Done: " ++ taskText)

-- | Like 'runTaskWithStatusReport', for a step that has more to say when it
-- succeeds than that it's done (e.g. where its result ended up). It takes that
-- text too.
runTaskWithEndText :: (MonadIO m) => Reporter -> String -> String -> m a -> m a
runTaskWithEndText reporter taskText endText task = do
  liftIO $ reporter.send $ Msg.Start $ taskText ++ "..."
  result <- task
  liftIO $ reporter.send $ Msg.Success endText
  return result
