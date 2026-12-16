module Wasp.Cli.Shell.Capabilities
  ( Capabilities (..),
  )
where

-- | What can be done through a shell, decided once when the shell is created.
data Capabilities = Capabilities
  { canPrompt :: Bool
  }
