module Wasp.Cli.Command.Deps
  ( deps,
  )
where

import Control.Monad.Except (throwError)
import Wasp.Cli.Command (Command, CommandError (..))
import Wasp.Util.TextStyle (styleCode)

-- | TODO: Remove this stub in Wasp 0.28.
-- Wasp 0.27 dropped `wasp deps`, because Wasp's dependencies are regular npm
-- packages of the project now.
deps :: Command ()
deps =
  throwError
    $ CommandError "The `wasp deps` command was removed"
    $ "Use your package manager instead, for example " ++ styleCode "npm ls" ++ "."
