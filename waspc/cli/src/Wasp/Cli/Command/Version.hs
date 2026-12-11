module Wasp.Cli.Command.Version
  ( printVersion,
  )
where

import Control.Monad.Except (catchError)
import Control.Monad.IO.Class (liftIO)
import Data.Either (fromRight)
import Wasp.Cli.Command (Command, require)
import Wasp.Cli.Command.Message (cliWriteLineC, cliWriteRawOutputC)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Node.PackageManager (defaultPackageManager, detectInvokingPackageManager, detectProjectPackageManagerOrDefault)
import Wasp.NpmPackageNames (waspNpmPackageName)
import Wasp.Util (indent)
import Wasp.Util.IO.Process (OutputStream (..))
import Wasp.Util.InstallMethod (getGlobalInstallationCommand, getProjectInstallationCommand, legacyVersionsNote)
import Wasp.Version (getWaspCliNpmPackageVersion)

printVersion :: Command ()
printVersion = do
  liftIO getWaspCliNpmPackageVersion >>= cliWriteLineC . show
  packageManager <- detectPackageManager
  cliWriteRawOutputC Stderr . (++ "\n") $
    unlines
      [ "",
        "Each project runs the Wasp version of its `" ++ waspNpmPackageName ++ "` dependency. To switch a project to Wasp x.y.z, run this in the project directory:",
        indent 2 $ getProjectInstallationCommand packageManager "x.y.z",
        "",
        "To instead install the latest Wasp CLI globally, run:",
        indent 2 $ getGlobalInstallationCommand Nothing,
        legacyVersionsNote,
        "",
        "Check https://github.com/wasp-lang/wasp/releases for the list of valid versions, including the latest one."
      ]
  where
    detectPackageManager = detectProjectPackageManagerInCurrentDir `catchError` const (liftIO detectInvokingPackageManagerOrDefault)

    detectProjectPackageManagerInCurrentDir = do
      InWaspProject waspProjectDir <- require
      liftIO $ detectProjectPackageManagerOrDefault waspProjectDir

    detectInvokingPackageManagerOrDefault = fromRight defaultPackageManager <$> detectInvokingPackageManager
