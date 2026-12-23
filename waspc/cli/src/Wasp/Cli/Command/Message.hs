module Wasp.Cli.Command.Message
  ( cliSendMessageC,
    cliWriteRawOutputC,
    cliWriteLineC,
    runTaskC,
    runTaskWithSuccessDetailsC,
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
import Wasp.Cli.Command (Command, CommandError (..), getConsole)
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

runTaskC :: String -> Command a -> Command a
runTaskC taskText = runTaskWithSuccessDetailsC taskText (const "")

-- | Like 'runTaskC', with the details to show on the end line of a success
-- (e.g. "2 warnings"). A failure's end line counts the problems of its error.
runTaskWithSuccessDetailsC :: String -> (a -> String) -> Command a -> Command a
runTaskWithSuccessDetailsC taskText describeSuccess task = do
  console <- getConsole
  result <- runTaskWithEndDescription console.reporter taskText describeEnd $ (Right <$> task) `catchError` (return . Left)
  either throwError return result
  where
    describeEnd = either (TaskFailed . describeFailure) (TaskSucceeded . describeSuccess)

    describeFailure commandError = describeFailureProblemCounts (length commandError.errors) (length commandError.warnings)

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
