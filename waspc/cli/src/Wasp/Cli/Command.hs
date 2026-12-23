module Wasp.Cli.Command
  ( Command,
    runCommand,
    runCommandSilently,
    getConsole,
    CommandError (..),
    singleProblemError,
    toolProblemError,
    addWarnings,
    reportWarningsAddedBy,
    countWarningsAddedBy,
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
import Control.Exception qualified as E
import Control.Monad (void)
import Control.Monad.Catch (MonadCatch, MonadMask, MonadThrow)
import Control.Monad.Error.Class (MonadError)
import Control.Monad.Except (ExceptT, runExceptT)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Reader (ReaderT, ask, asks, runReaderT)
import Control.Monad.State.Strict (StateT, evalStateT, gets, modify)
import Data.Data (Typeable, cast)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Maybe (mapMaybe)
import System.Exit (exitFailure)
import Wasp.Cli.Console (Console (..), PromptInputEnded (..))
import Wasp.Cli.Console.Prompter (ConfirmationDeclined (..))
import Wasp.Message qualified as Msg
import Wasp.Problem (Problem (..), ToolOutput)
import Wasp.Reporter (Reporter (..))
import Wasp.Util (indent)
import Wasp.Util.IO.Retry (MonadRetry (..))
import Wasp.Util.TextStyle (styleLiteral)

newtype Command a = Command {unCommand :: ReaderT CommandContext (StateT [Requirement] (ExceptT CommandError IO)) a}
  deriving (Functor, Applicative, Monad, MonadIO, MonadError CommandError, MonadThrow, MonadCatch, MonadMask)

instance MonadRetry Command where
  rThreadDelay = liftIO . threadDelay

data CommandContext = CommandContext
  { console :: Console,
    -- | The warnings that the command has added and that nobody has reported
    -- yet. They outlive a failure of the command.
    unreportedWarningsRef :: IORef [Problem]
  }

-- | Runs the command and ends the program if it didn't succeed. This is the
-- only place that prints a command's error and picks the exit code. It also
-- reports the warnings that the command added and nobody has reported yet.
runCommand :: Console -> Command a -> IO ()
runCommand console cmd = do
  (commandOutcome, unreportedWarnings) <- tryRunningCommand console cmd
  case commandOutcome of
    Succeeded -> reportWarnings console.reporter unreportedWarnings
    Failed cmdError -> do
      reportCommandError console.reporter cmdError
      reportWarnings console.reporter unreportedWarnings
      exitFailure
    Aborted -> do
      console.reporter.send $ Msg.Info "Aborted."
      exitFailure
    HitInternalError e -> do
      console.reporter.send $
        Msg.Failure
          "Internal Wasp error"
          ( "This is a bug in Wasp. Please report it at "
              ++ styleLiteral newIssueUrl
              ++ " and include the following error:\n"
              ++ indent 2 (show e)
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
getConsole = Command $ asks (.console)

-- | Adds warnings for the user. A command never reports its warnings itself:
-- 'reportWarningsAddedBy' does it once a part of the command is done, and
-- 'runCommand' does it for the rest once the command ends.
addWarnings :: [Problem] -> Command ()
addWarnings warnings = do
  context <- Command ask
  liftIO $ modifyIORef' context.unreportedWarningsRef (++ warnings)

-- | Runs a part of the command and then reports the warnings that it added.
-- If that part fails, its warnings stay unreported, so that they end up
-- after the error.
reportWarningsAddedBy :: Command a -> Command a
reportWarningsAddedBy commandPart = do
  context <- Command ask
  unreportedWarningsCountBefore <- liftIO $ length <$> readIORef context.unreportedWarningsRef
  result <- commandPart
  addedWarnings <- liftIO $ atomicModifyIORef' context.unreportedWarningsRef $ splitAt unreportedWarningsCountBefore
  liftIO $ reportWarnings context.console.reporter addedWarnings
  return result

-- TODO: What if we want to recognize errors in order to handle them?
--   Should we add _commandErrorType? Should CommandError be parametrized by it, is that even possible?
newtype CommandError = CommandError {errors :: [Problem]}

-- | For a command that fails for one reason.
singleProblemError :: String -> String -> CommandError
singleProblemError problemHeadline problemDetails =
  CommandError {errors = [Problem {headline = problemHeadline, details = problemDetails, toolOutput = Nothing}]}

-- | For a command that fails because a tool that Wasp ran has failed.
toolProblemError :: String -> ToolOutput -> CommandError
toolProblemError problemHeadline failedToolOutput =
  CommandError {errors = [Problem {headline = problemHeadline, details = "", toolOutput = Just failedToolOutput}]}

-- | Every error is a message of its own.
reportCommandError :: Reporter -> CommandError -> IO ()
reportCommandError reporter cmdError = reportErrors reporter cmdError.errors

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

-- | Runs a part of the command and says how many warnings it added that
-- nobody has reported yet.
countWarningsAddedBy :: Command a -> Command (a, Int)
countWarningsAddedBy commandPart = do
  context <- Command ask
  unreportedWarningsCountBefore <- liftIO $ length <$> readIORef context.unreportedWarningsRef
  result <- commandPart
  unreportedWarningsCountAfter <- liftIO $ length <$> readIORef context.unreportedWarningsRef
  return (result, unreportedWarningsCountAfter - unreportedWarningsCountBefore)

-- | Returns how the command ended, and the warnings that it added and nobody
-- has reported yet.
tryRunningCommand :: Console -> Command a -> IO (CommandOutcome, [Problem])
tryRunningCommand console cmd = do
  unreportedWarningsRef <- newIORef []
  let context = CommandContext {console, unreportedWarningsRef}
  commandOutcome <-
    (runExceptT (flip evalStateT [] $ flip runReaderT context $ unCommand cmd) >>= either failWith (const $ return Succeeded))
      `E.catches` [ E.Handler $ \ConfirmationDeclined -> return Aborted,
                    E.Handler $ \PromptInputEnded -> return Aborted,
                    E.Handler $ return . HitInternalError
                  ]
  unreportedWarnings <- readIORef unreportedWarningsRef
  return (commandOutcome, unreportedWarnings)
  where
    -- An error's text is lazy, so an internal error hidden in it would only
    -- surface once the text is printed, outside of the handlers above.
    failWith cmdError = E.evaluate $ showProblemsOf cmdError `deepseq` Failed cmdError
    -- 'show' goes through every text of a problem, its tool output included.
    showProblemsOf cmdError = map show cmdError.errors

data CommandOutcome
  = Succeeded
  | Failed CommandError
  | Aborted
  | -- | A bug in Wasp: the command called 'error' where it should have ended
    -- in one of the ways above.
    HitInternalError E.ErrorCall
