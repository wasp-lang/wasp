module Wasp.Cli.Command.Message
  ( cliSendMessageC,
    cliWriteRawOutputC,
    cliWriteLineC,
    runTaskC,
    describeProblemCounts,
    describeFailureProblemCounts,
    handOverTerminalC,
  )
where

import Control.Monad.Except (catchError, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.List (intercalate)
import Data.Maybe (mapMaybe)
import Data.Text qualified as T
import Wasp.Cli.Command (Command, CommandError (..), countWarningsAddedBy, getConsole, reportWarningsAddedBy)
import Wasp.Cli.Console (Console (..))
import Wasp.Message qualified as Msg
import Wasp.Reporter (Reporter (..), TaskEnd (..), runTaskWithEndDescription)
import Wasp.Util.IO.Process (OutputStream (..))

cliSendMessageC :: Msg.Message -> Command ()
cliSendMessageC message = do
  console <- getConsole
  liftIO $ console.reporter.send message

cliWriteRawOutputC :: OutputStream -> String -> Command ()
cliWriteRawOutputC outputStream text = do
  console <- getConsole
  liftIO $ console.writeRawOutput outputStream $ T.pack text

cliWriteLineC :: String -> Command ()
cliWriteLineC text = cliWriteRawOutputC Stdout $ text ++ "\n"

-- | The warnings that a task adds are reported once it has succeeded, after
-- the line that says so. That line counts them (e.g. "2 warnings"), and the
-- line of a failure counts the errors too.
runTaskC :: String -> Command a -> Command a
runTaskC taskText task = do
  console <- getConsole
  reportWarningsAddedBy $ do
    (taskResult, _) <-
      runTaskWithEndDescription console.reporter taskText describeEnd
        $ countWarningsAddedBy
        $ (Right <$> task) `catchError` (return . Left)
    either throwError return taskResult
  where
    describeEnd (Right _, addedWarningsCount) = TaskSucceeded $ describeProblemCounts 0 addedWarningsCount
    describeEnd (Left commandError, addedWarningsCount) = TaskFailed $ describeFailureProblemCounts (length commandError.errors) addedWarningsCount

-- | Like 'describeProblemCounts', for a failure. A single error goes without a
-- count, because most failures are one.
describeFailureProblemCounts :: Int -> Int -> String
describeFailureProblemCounts 1 0 = ""
describeFailureProblemCounts errorsCount warningsCount = describeProblemCounts errorsCount warningsCount

-- | E.g. "1 error, 2 warnings". Empty when there are no problems.
describeProblemCounts :: Int -> Int -> String
describeProblemCounts errorsCount warningsCount =
  intercalate ", " $ mapMaybe describeCount [(errorsCount, "error"), (warningsCount, "warning")]
  where
    describeCount :: (Int, String) -> Maybe String
    describeCount (0, _) = Nothing
    describeCount (1, name) = Just $ "1 " ++ name
    describeCount (count, name) = Just $ show count ++ " " ++ name ++ "s"

-- | See 'handOverTerminal'.
handOverTerminalC :: Command a -> Command a
handOverTerminalC action = do
  console <- getConsole
  handOverTerminal console action
