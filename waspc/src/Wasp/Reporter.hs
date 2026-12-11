module Wasp.Reporter
  ( Reporter (..),
    runTaskWithStatusReport,
  )
where

import Control.Monad.IO.Class (MonadIO, liftIO)
import qualified Wasp.Message as Msg

-- | How Wasp says things to the user.
newtype Reporter = Reporter
  { send :: Msg.Message -> IO ()
  }

-- | Runs a step of work and tells the user how it goes. It takes the text to
-- show while the step runs and the text to show once it succeeds. A step that
-- fails says nothing of its own, and its error passes on unchanged.
runTaskWithStatusReport :: (MonadIO m) => Reporter -> String -> String -> m a -> m a
runTaskWithStatusReport reporter runningText successText task = do
  liftIO $ reporter.send $ Msg.Start runningText
  result <- task
  liftIO $ reporter.send $ Msg.Success successText
  return result
