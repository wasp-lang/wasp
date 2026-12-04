module Wasp.Cli.Command.Install
  ( install,
  )
where

import Control.Monad.Except (throwError)
import Wasp.Cli.Command (Command, CommandError (..))
import Wasp.Node.PackageManager (defaultPackageManager, makeInstallCommand, showPackageManagerCommand)
import Wasp.Util.TextStyle (styleCode)

-- | TODO: Remove this stub in Wasp 0.28.
-- Wasp 0.27 dropped `wasp install`, because the project's package manager
-- installs Wasp now.
install :: Command ()
install =
  throwError
    $ CommandError "The `wasp install` command was removed"
    $ "Run " ++ styleCode (showPackageManagerCommand $ makeInstallCommand defaultPackageManager) ++ ", or the install command of your package manager, instead."
