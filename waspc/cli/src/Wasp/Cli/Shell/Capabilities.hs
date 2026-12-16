module Wasp.Cli.Shell.Capabilities
  ( Capabilities (..),
    Surroundings (..),
    decideCapabilities,
  )
where

-- | What can be done through a shell, decided once when the shell is created.
data Capabilities = Capabilities
  { canPrompt :: Bool,
    -- | Styling means colours (and anything else that only a terminal shows
    -- properly).
    canStyleOutput :: Bool,
    canStyleErrorOutput :: Bool
  }
  deriving (Show, Eq)

-- | What Wasp runs in. Everything the capabilities depend on.
data Surroundings = Surroundings
  { isInputTerminal :: Bool,
    isOutputTerminal :: Bool,
    isErrorOutputTerminal :: Bool,
    isOnCi :: Bool,
    -- | The value of the @TERM@ environment variable.
    terminalType :: Maybe String,
    -- | The value of the @NO_COLOR@ environment variable.
    noColor :: Maybe String
  }

decideCapabilities :: Surroundings -> Capabilities
decideCapabilities surroundings =
  Capabilities
    { -- A question written into a file or a CI log is a question nobody sees.
      canPrompt = surroundings.isInputTerminal && isUserWatching surroundings.isOutputTerminal,
      canStyleOutput = canStyle surroundings.isOutputTerminal,
      canStyleErrorOutput = canStyle surroundings.isErrorOutputTerminal
    }
  where
    canStyle isTerminal = isUserWatching isTerminal && not isTerminalDumb && not isColorTurnedOff
    isUserWatching isTerminal = isTerminal && not surroundings.isOnCi
    isTerminalDumb = surroundings.terminalType == Just "dumb"
    -- https://no-color.org/: turned off when present and not an empty string.
    isColorTurnedOff = maybe False (not . null) surroundings.noColor
