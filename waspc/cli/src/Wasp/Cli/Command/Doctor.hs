module Wasp.Cli.Command.Doctor
  ( doctor,
  )
where

import Control.Monad (forM_, when)
import Control.Monad.Except (ExceptT (ExceptT), catchError, runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Either.Extra (eitherToMaybe)
import Data.Functor ((<&>))
import Data.Maybe (catMaybes)
import System.Directory (findExecutable)
import System.IO.Error (tryIOError)
import System.Info qualified
import System.Process (readProcessWithExitCode)
import Wasp.Cli.Command (Command, require)
import Wasp.Cli.Command.Message (cliWriteLineC)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Node.PackageManager
  ( PackageManager (..),
    UnsupportedPackageManager,
    detectInvokingPackageManager,
    detectProjectPackageManager,
    getUnsupportedPackageManagerErrorMessage,
  )
import Wasp.Node.Version qualified as NodeVersion
import Wasp.SemanticVersion qualified as SV
import Wasp.Util (trim)
import Wasp.Util.Docker qualified as Docker
import Wasp.Util.GitRev (gitRevDescription)
import Wasp.Util.TextStyle qualified as TextStyle
import Wasp.Version (getWaspCliNpmPackageVersion)

type Check a = ExceptT String IO a

-- | Runs a series of sanity checks on the user's environment and prints a
-- report. It is meant to help users (and us) figure out what might be wrong
-- with their setup.
--
-- It intentionally doesn't require a Wasp project and should never fail the
-- process: each check just reports its own result.
doctor :: Command ()
doctor = do
  cliWriteLineC $ TextStyle.applyStyles [TextStyle.Bold] "Checking your environment...\n"

  packageManager <- detectPackageManager

  forM_ (makeChecks packageManager) $ \(title, check) -> do
    result <- liftIO $ runExceptT check
    cliWriteLineC $ renderCheckResult title result

-- | The package manager that Wasp commands would use from the current
-- directory: the project's one inside a Wasp project, otherwise the one that
-- launched Wasp.
detectPackageManager :: Command (Either UnsupportedPackageManager PackageManager)
detectPackageManager = do
  maybeWaspProjectDir <- (Just <$> require) `catchError` const (return Nothing)
  liftIO $ case maybeWaspProjectDir of
    Just (InWaspProject waspProjectDir) -> detectProjectPackageManager waspProjectDir
    Nothing -> detectInvokingPackageManager

-- | The checks to run, each as a (title, check) pair. A check returns the text
-- to print after the title: `Right` if it succeeded, `Left` if it failed.
makeChecks :: Either UnsupportedPackageManager PackageManager -> [(String, Check String)]
makeChecks packageManager =
  [ ("Wasp", checkWasp),
    ("System", checkSystem),
    ("Node.js", makeToolVersionCheck "node" (Just NodeVersion.oldestWaspSupportedNodeVersion) (ExceptT NodeVersion.getUserNodeVersion)),
    packageManagerCheck,
    ("Docker", checkDocker >> return "running")
  ]
  where
    packageManagerCheck = case packageManager of
      Left unsupportedPackageManager ->
        ("Package manager", throwError $ getUnsupportedPackageManagerErrorMessage unsupportedPackageManager)
      Right supportedPackageManager ->
        ( supportedPackageManager.name,
          makeToolVersionCheck
            supportedPackageManager.executableName
            (NodeVersion.oldestWaspSupportedPackageManagerVersion supportedPackageManager)
            (ExceptT $ NodeVersion.getUserPackageManagerVersion supportedPackageManager)
        )

    makeToolVersionCheck executableName maybeMinVersion getCurrentVersion =
      checkToolExists executableName
        >> checkToolVersion maybeMinVersion getCurrentVersion
        <&> show

renderCheckResult :: String -> Either String String -> String
renderCheckResult title result =
  symbol ++ " " ++ title ++ ": " ++ detail
  where
    detail = either id id result
    symbol = case result of
      Right _ -> TextStyle.applyStyles [TextStyle.Green] "[✓]"
      Left _ -> TextStyle.applyStyles [TextStyle.Red] "[✗]"

checkWasp :: Check String
checkWasp = liftIO $ (++ gitInfo) . show <$> getWaspCliNpmPackageVersion
  where
    gitInfo = maybe "" (\description -> " (git " ++ description ++ ")") gitRevDescription

checkSystem :: Check String
checkSystem =
  unwords . filter (not . null) . catMaybes
    <$> sequence
      [ return $ Just System.Info.os,
        liftIO $ eitherToMaybe <$> getOsVersion,
        return $ Just System.Info.arch
      ]
  where
    getOsVersion = tryIOError $ do
      (_exitCode, stdout, _stderr) <- readProcessWithExitCode "uname" ["-r"] ""
      return $ trim stdout

checkDocker :: Check ()
checkDocker =
  checkToolExists "docker"
    >> withExceptT
      (const "docker daemon is not running")
      (ExceptT Docker.checkDockerDaemonConnection)

checkToolVersion :: Maybe SV.Version -> Check SV.Version -> Check SV.Version
checkToolVersion maybeMinVersion getUserVersion = do
  userVersion <- getUserVersion
  forM_ maybeMinVersion $ \minVersion ->
    when (userVersion < minVersion)
      $ throwError
      $ show userVersion ++ " (Wasp requires at least " ++ show minVersion ++ ")"
  return userVersion

checkToolExists :: String -> Check ()
checkToolExists toolName =
  liftIO (findExecutable toolName)
    >>= \case
      Just _ -> return ()
      Nothing -> throwError "not found in PATH"
