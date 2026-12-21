module Wasp.Cli.Command.Message
  ( cliSendMessageC,
    cliWriteRawOutputC,
    cliWriteLineC,
    runTaskC,
    runTaskWithEndTextC,
  )
where

import Control.Monad.IO.Class (liftIO)
import Data.Text qualified as T
import Wasp.Cli.Command (Command, getConsole)
import Wasp.Cli.Console (Console (..))
import Wasp.Message qualified as Msg
import Wasp.Reporter (Reporter (..), runTaskWithEndText, runTaskWithStatusReport)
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
runTaskC taskText task = do
  console <- getConsole
  runTaskWithStatusReport console.reporter taskText task

runTaskWithEndTextC :: String -> String -> Command a -> Command a
runTaskWithEndTextC taskText endText task = do
  console <- getConsole
  runTaskWithEndText console.reporter taskText endText task
