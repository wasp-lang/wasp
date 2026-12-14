module Wasp.Cli.Command.Message
  ( cliSendMessageC,
    cliWriteRawOutputC,
    cliWriteLineC,
    cliWriteDataC,
    runTaskC,
    handOverTerminalC,
  )
where

import Control.Monad.IO.Class (liftIO)
import qualified Data.Text as T
import Wasp.Cli.Command (Command, getConsole)
import Wasp.Cli.Console (Console (..))
import qualified Wasp.Message as Msg
import Wasp.Reporter (Reporter (..), runTaskWithStatusReport)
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

cliWriteDataC :: String -> Command ()
cliWriteDataC text = do
  console <- getConsole
  liftIO $ console.writeData text

-- | See 'runTaskWithStatusReport'.
runTaskC :: String -> String -> String -> Command a -> Command a
runTaskC runningText successText failedText task = do
  console <- getConsole
  runTaskWithStatusReport console.reporter runningText successText failedText task

-- | See 'handOverTerminal'.
handOverTerminalC :: Command a -> Command a
handOverTerminalC action = do
  console <- getConsole
  handOverTerminal console action
