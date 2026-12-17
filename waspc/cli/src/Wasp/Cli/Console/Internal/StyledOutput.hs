-- | The call sites mark parts of their text with styles (e.g. code), whatever
-- the output is. The functions here write such a text without the styles that
-- the output can't show.
module Wasp.Cli.Console.Internal.StyledOutput
  ( writeStyledLine,
    writeStyled,
    displayStyledLine,
    askStyled,
  )
where

import Data.Text qualified as T
import Wasp.Cli.Shell (InteractiveTerminal, Shell)
import Wasp.Cli.Shell qualified as Shell
import Wasp.Util.IO.Process (OutputStream)
import Wasp.Util.TextStyle qualified as TextStyle

writeStyledLine :: Shell -> OutputStream -> String -> IO ()
writeStyledLine shell outputStream
  | Shell.showsStyles shell outputStream = Shell.writeLine shell outputStream
  | otherwise = Shell.writeLine shell outputStream . TextStyle.stripStyles

writeStyled :: Shell -> OutputStream -> T.Text -> IO ()
writeStyled shell outputStream
  | Shell.showsStyles shell outputStream = Shell.write shell outputStream
  | otherwise = Shell.write shell outputStream . T.pack . TextStyle.stripStyles . T.unpack

displayStyledLine :: InteractiveTerminal -> String -> IO ()
displayStyledLine terminal
  | Shell.showsTerminalStyles terminal = Shell.displayLine terminal
  | otherwise = Shell.displayLine terminal . TextStyle.stripStyles

askStyled :: InteractiveTerminal -> String -> IO String
askStyled terminal
  | Shell.showsTerminalStyles terminal = Shell.ask terminal
  | otherwise = Shell.ask terminal . TextStyle.stripStyles
