-- | The call sites mark parts of their text with styles (e.g. code), whatever
-- the output is. The functions here write such a text without the styles that
-- the output can't show.
module Wasp.Cli.Console.Internal.StyledOutput
  ( writeStyledLine,
    writeStyled,
  )
where

import Data.Text qualified as T
import Wasp.Cli.Shell (Output, showsStyles)
import Wasp.Cli.Shell qualified as Shell
import Wasp.Util.TextStyle qualified as TextStyle

writeStyledLine :: Output -> String -> IO ()
writeStyledLine output
  | showsStyles output = Shell.writeLine output
  | otherwise = Shell.writeLine output . TextStyle.stripStyles

writeStyled :: Output -> T.Text -> IO ()
writeStyled output
  | showsStyles output = Shell.write output
  | otherwise = Shell.write output . T.pack . TextStyle.stripStyles . T.unpack
