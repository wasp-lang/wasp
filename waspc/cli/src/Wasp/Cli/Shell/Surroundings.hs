module Wasp.Cli.Shell.Surroundings
  ( Surroundings (..),
    isOutputWatched,
    canOutputShowStyles,
  )
where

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

-- | Whether a person sees what is written to the output, as it's written.
isOutputWatched :: Surroundings -> Bool
isOutputWatched surroundings = surroundings.isOutputTerminal && not surroundings.isOnCi

-- | Styling means colours (and anything else that only a terminal shows
-- properly).
canOutputShowStyles :: Surroundings -> Bool
canOutputShowStyles surroundings = surroundings.isOutputTerminal && not isTerminalDumb && not isColorTurnedOff
  where
    isTerminalDumb = surroundings.terminalType == Just "dumb"
    -- https://no-color.org/: turned off when present and not an empty string.
    isColorTurnedOff = maybe False (not . null) surroundings.noColor
