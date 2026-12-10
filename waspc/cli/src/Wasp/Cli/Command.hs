{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Wasp.Cli.Command
  ( Command,
    runCommand,
    runCommandSilently,
    getConsole,
    CommandError (..),
    singleProblemError,
    toolProblemError,
    reportCommandError,
    reportErrors,
    reportWarnings,

    -- * Requirements

    -- There are some requirements we want to assert in command code, such as
    -- ensuring the command is being run inside a wasp project directory. We
    -- might end up wanting to check each requirement multiple times, especially
    -- if we want the value from it (like getting the wasp project directory),
    -- but we also want to avoid duplicating work. Using 'require' results in
    -- checked requirements being stored so they can be immediately retrieved
    -- when checking the same requirements additional times.
    --
    -- See instances of 'Requirable' (each in its own module under
    -- @Wasp.Cli.Command.Require@) for what kinds of requirements are supported.
    -- To implement a new requirable type, give your type an instance of
    -- 'Requirable' in its own module under @Wasp.Cli.Command.Require@.
    require,
    Requirable (checkRequirement),
  )
where

import Control.Concurrent (threadDelay)
import Control.DeepSeq (deepseq)
import qualified Control.Exception as E
import Control.Monad (void)
import Control.Monad.Catch (MonadCatch, MonadMask, MonadThrow)
import Control.Monad.Error.Class (MonadError)
import Control.Monad.Except (ExceptT, runExceptT)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Reader (ReaderT, ask, runReaderT)
import Control.Monad.State.Strict (StateT, evalStateT, gets, modify)
import Data.Data (Typeable, cast)
import Data.Maybe (isJust, mapMaybe)
import System.Exit (ExitCode, exitFailure)
import Wasp.Cli.Console (Console (..), PromptInputEnded (..))
import Wasp.Cli.Console.Prompter (ConfirmationDeclined (..))
import Wasp.Cli.Console.Reporter (Reporter (..))
import qualified Wasp.Message as Msg
import Wasp.Problem (Problem (..), ToolOutput)
import Wasp.Util (indent)
import Wasp.Util.IO.Retry (MonadRetry (..))
import Wasp.Util.TextStyle (styleLiteral)

newtype Command a = Command {_runCommand :: ReaderT Console (StateT [Requirement] (ExceptT CommandError IO)) a}
  deriving (Functor, Applicative, Monad, MonadIO, MonadError CommandError, MonadThrow, MonadCatch, MonadMask)

instance MonadRetry Command where
  rThreadDelay = liftIO . threadDelay

-- | Runs the command and ends the program if it didn't succeed. This is the
-- only place that prints a command's error and picks the exit code.
runCommand :: Console -> Command a -> IO ()
runCommand console cmd =
  tryRunningCommand console cmd >>= \case
    Succeeded -> return ()
    Failed cmdError -> do
      reportCommandError console.reporter cmdError
      exitFailure
    Aborted -> do
      console.reporter.send $ Msg.Info "Aborted."
      exitFailure
    HitBug unexpectedException -> do
      console.reporter.send $
        Msg.Failure
          "Unexpected error"
          ( "This is most likely a bug in Wasp. Please report it at "
              ++ styleLiteral newIssueUrl
              ++ " and include the following error:\n"
              ++ indent 2 (E.displayException unexpectedException)
          )
          Nothing
      exitFailure
  where
    newIssueUrl = "https://github.com/wasp-lang/wasp/issues/new"

-- | Runs the command for its effects only: it never prints an error and never
-- ends the program, whatever happens in the command.
runCommandSilently :: Console -> Command a -> IO ()
runCommandSilently console cmd = void $ tryRunningCommand console cmd

getConsole :: Command Console
getConsole = Command ask

-- TODO: What if we want to recognize errors in order to handle them?
--   Should we add _commandErrorType? Should CommandError be parametrized by it, is that even possible?
data CommandError = CommandError
  { _errors :: ![Problem],
    -- TODO: Review before merging. Only a failed compile puts warnings into
    -- its error. Everywhere else, warnings are messages that a command sends
    -- while it runs, and `runCommand` only reports how the command ended.
    _warnings :: ![Problem]
  }

-- | For a command that fails for one reason.
singleProblemError :: String -> String -> CommandError
singleProblemError problemHeadline problemDetails =
  CommandError
    { _errors = [Problem {headline = problemHeadline, details = problemDetails, toolOutput = Nothing}],
      _warnings = []
    }

-- | For a command that fails because a tool that Wasp ran has failed.
toolProblemError :: String -> ToolOutput -> CommandError
toolProblemError problemHeadline failedToolOutput =
  CommandError
    { _errors = [Problem {headline = problemHeadline, details = "", toolOutput = Just failedToolOutput}],
      _warnings = []
    }

-- | Every error and every warning is a message of its own, errors first.
reportCommandError :: Reporter -> CommandError -> IO ()
reportCommandError reporter cmdError = do
  reportErrors reporter $ _errors cmdError
  reportWarnings reporter $ _warnings cmdError

reportErrors :: Reporter -> [Problem] -> IO ()
reportErrors reporter = mapM_ $ \reportedError -> reporter.send $ Msg.Failure reportedError.headline reportedError.details reportedError.toolOutput

reportWarnings :: Reporter -> [Problem] -> IO ()
reportWarnings reporter = mapM_ $ \reportedWarning -> reporter.send $ Msg.Warning reportedWarning.headline reportedWarning.details reportedWarning.toolOutput

data Requirement where
  Requirement :: (Requirable r) => r -> Requirement

class (Typeable r) => Requirable r where
  -- | Check if the requirement is met and return a value representing that
  -- requirement.
  --
  -- This function must always return a value: if the requirement is not met,
  -- throw a 'CommandError'.
  checkRequirement :: Command r

-- | Assert that a requirement is met and receive information about that
-- requirement, if any is offered.
--
-- To use, pattern match on the result, e.g.
--
-- @
-- do
--   HasDbConnection <- require
-- @
require :: (Requirable r) => Command r
require =
  Command (gets (mapMaybe cast)) >>= \case
    (req : _) -> return req
    [] -> do
      -- Requirement hasn't been met, so run the check
      req <- checkRequirement
      Command $ modify (Requirement req :)
      return req

tryRunningCommand :: Console -> Command a -> IO CommandOutcome
tryRunningCommand console cmd =
  (runExceptT (flip evalStateT [] $ flip runReaderT console $ _runCommand cmd) >>= either failWith (const $ return Succeeded))
    `E.catch` \(exception :: E.SomeException) ->
      maybe (E.throwIO exception) return (getOutcomeOfException exception)
  where
    -- An error's text is lazy, so an internal error hidden in it would only
    -- surface once the text is printed, outside of the handlers above.
    failWith cmdError = E.evaluate $ showProblemsOf cmdError `deepseq` Failed cmdError
    -- 'show' goes through every text of a problem, its tool output included.
    showProblemsOf cmdError = map show $ _errors cmdError ++ _warnings cmdError

-- | Returns 'Nothing' for the exceptions that are not a command's outcome and
-- have to pass through: the ones that end the program with an exit code, and
-- the ones that stop a thread from the outside, like Ctrl+C.
getOutcomeOfException :: E.SomeException -> Maybe CommandOutcome
getOutcomeOfException exception
  | Just ConfirmationDeclined <- E.fromException exception = Just Aborted
  | Just PromptInputEnded <- E.fromException exception = Just Aborted
  | isExit || isAsyncException = Nothing
  | otherwise = Just $ HitBug exception
  where
    isExit = isJust (E.fromException exception :: Maybe ExitCode)
    isAsyncException = isJust (E.fromException exception :: Maybe E.SomeAsyncException)

data CommandOutcome
  = Succeeded
  | Failed CommandError
  | Aborted
  | -- | A bug in Wasp: the command threw an exception where it should have
    -- ended in one of the ways above.
    HitBug E.SomeException
