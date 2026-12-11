module Wasp.Message
  ( Message (..),
    SendMessage,
    runTaskWithStatusReport,
  )
where

import Control.Monad.IO.Class (MonadIO, liftIO)

-- This module defines a simple protocol for sending progress messages to a
-- UI (like the CLI).
-- The idea is that we want to report on phases that start, end either in
-- success or failure, and can send warnings along the way.
-- We use this protocol to give the generator (and in particular the setup phase)
-- the capability to report on progress messages.
-- This protocol is for sending messages for display in a UI.
-- If you need success or failure another purpose use return values.

data Message = Info String | Start String | Success String | Failure String String | Warning String String

type SendMessage = Message -> IO ()

-- | Runs a step of work and tells the user how it goes. It takes the text to
-- show while the step runs and the text to show once it succeeds. A step that
-- fails says nothing of its own, and its error passes on unchanged.
runTaskWithStatusReport :: (MonadIO m) => SendMessage -> String -> String -> m a -> m a
runTaskWithStatusReport sendMessage runningText successText task = do
  liftIO $ sendMessage $ Start runningText
  result <- task
  liftIO $ sendMessage $ Success successText
  return result
