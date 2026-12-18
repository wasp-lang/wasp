module Wasp.Cli.Shell.Surroundings
  ( Surroundings (..),
    getSurroundings,
    isOutputWatched,
    canOutputShowStyles,
  )
where

import System.Environment (lookupEnv)
import Wasp.Util (checkIfOnCi)

-- | What an output of Wasp ends up in. Everything that we decide about the
-- output depends on this.
data Surroundings = Surroundings
  { isOutputTerminal :: Bool,
    isOnCi :: Bool,
    -- | The value of the @TERM@ environment variable.
    terminalType :: Maybe String,
    -- | The value of the @NO_COLOR@ environment variable.
    noColor :: Maybe String
  }

-- | This is the only place that looks at where Wasp runs to decide how to talk
-- to the user.
getSurroundings :: Maybe Bool -> IO Surroundings
getSurroundings isOutputKnownAsTerminal = do
  isOnCi <- checkIfOnCi
  terminalType <- lookupEnv "TERM"
  noColor <- lookupEnv "NO_COLOR"
  return
    Surroundings
      { -- When the check failed, we don't count on there being a terminal.
        isOutputTerminal = isOutputKnownAsTerminal == Just True,
        isOnCi,
        terminalType,
        noColor
      }

-- | Whether a person sees what is written to the output, as it's written.
isOutputWatched :: Surroundings -> Bool
isOutputWatched surroundings = surroundings.isOutputTerminal && not surroundings.isOnCi

-- | Styling means colors (and anything else that only a terminal shows
-- properly).
canOutputShowStyles :: Surroundings -> Bool
canOutputShowStyles surroundings = surroundings.isOutputTerminal && not isTerminalDumb && not isColorTurnedOff
  where
    isTerminalDumb = surroundings.terminalType == Just "dumb"
    -- https://no-color.org/: turned off when present and not an empty string.
    isColorTurnedOff = maybe False (not . null) surroundings.noColor
