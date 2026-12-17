-- | The call sites mark parts of their text with styles (e.g. code), whatever
-- the output is. The functions here write such a text without the styles that
-- the output can't show.
module Wasp.Cli.Console.Internal.StyledOutput
  ( writeStyledLine,
    writeStyled,
    writeStyledPrompt,
  )
where

import Data.Text qualified as T
import Wasp.Cli.Shell (InteractiveTerminal, Shell)
import Wasp.Cli.Shell qualified as Shell
import Wasp.Util.IO.Process (OutputStream)
import Wasp.Util.TextStyle qualified as TextStyle

writeStyledLine :: Shell -> OutputStream -> String -> IO ()
writeStyledLine shell outputStream =
  Shell.writeLine shell outputStream . dropStylesUnless (Shell.showsStyles shell outputStream)

writeStyled :: Shell -> OutputStream -> T.Text -> IO ()
writeStyled shell outputStream
  | Shell.showsStyles shell outputStream = Shell.write shell outputStream
  | otherwise = Shell.write shell outputStream . T.pack . TextStyle.stripStyles . T.unpack

writeStyledPrompt :: InteractiveTerminal -> String -> IO ()
writeStyledPrompt terminal =
  Shell.writePrompt terminal . T.pack . dropStylesUnless (Shell.showsPromptStyles terminal)

dropStylesUnless :: Bool -> String -> String
dropStylesUnless areStylesShown = if areStylesShown then id else TextStyle.stripStyles
