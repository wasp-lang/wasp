-- | Whether what Wasp writes can carry text styles. Only "Wasp.Cli.Console"
-- and the modules next to this one use it.
module Wasp.Cli.Console.Internal.OutputStyle
  ( OutputStyle (..),
    getOutputStyle,
    renderInOutputStyle,
  )
where

import Wasp.Cli.Shell (Shell, getCapabilities)
import Wasp.Cli.Shell.Capabilities (Capabilities (..))
import Wasp.Util.IO.Process (OutputStream (..))
import Wasp.Util.TextStyle qualified as TextStyle

data OutputStyle
  = -- | For a terminal that shows colours and other text styles.
    Styled
  | -- | For everything else, e.g. a file or a pipe.
    Plain

getOutputStyle :: Shell -> OutputStream -> OutputStyle
getOutputStyle shell outputStream = if canStyle then Styled else Plain
  where
    canStyle = case outputStream of
      Stdout -> capabilities.canStyleOutput
      Stderr -> capabilities.canStyleErrorOutput
    capabilities = getCapabilities shell

-- | The call sites mark parts of their text with styles (e.g. code), whatever
-- the output is. This drops the styles that the output can't show.
renderInOutputStyle :: OutputStyle -> String -> String
renderInOutputStyle Styled = id
renderInOutputStyle Plain = TextStyle.stripStyles
