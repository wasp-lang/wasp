module Wasp.Message (Message (..)) where

import Wasp.Problem (ToolOutput)

-- This module defines a simple protocol for sending progress messages to a
-- UI (like the CLI).
-- This protocol is for sending messages for display in a UI.
-- If you need success or failure another purpose use return values.

data Message
  = Info String
  | -- | A task started. Only 'Wasp.Reporter.runTaskWithStatusReport' sends it.
    TaskStarted String
  | Success String
  | -- | A task succeeded. Only 'Wasp.Reporter.runTaskWithStatusReport' sends it.
    TaskSucceeded String
  | -- | A task failed. Only 'Wasp.Reporter.runTaskWithStatusReport' sends it.
    TaskFailed String
  | -- | A task was stopped from the outside (e.g. Ctrl+C). Only
    -- 'Wasp.Reporter.runTaskWithStatusReport' sends it.
    TaskInterrupted
  | -- | What went wrong, then the details (more about it, or how to fix it),
    -- and then what the tool that ran into it printed, if it was a tool. The
    -- details can be empty.
    Failure String String (Maybe ToolOutput)
  | -- | Has the same parts as 'Failure'.
    Warning String String (Maybe ToolOutput)
