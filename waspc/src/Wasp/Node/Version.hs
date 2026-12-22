module Wasp.Node.Version
  ( VersionCheckResult,
    oldestWaspSupportedNodeVersion,
    oldestWaspSupportedPackageManagerVersion,
    isRangeInWaspSupportedRange,
    checkUserNodeMeetsWaspRequirements,
    checkUserPackageManagerMeetsWaspRequirements,
    getUserNodeVersion,
    getUserPackageManagerVersion,
  )
where

import Data.Bifunctor (first)
import Data.Conduit.Process.Typed (ExitCode (..))
import Data.Functor ((<&>))
import System.IO.Error (catchIOError, isDoesNotExistError)
import System.Process (readProcessWithExitCode)
import Wasp.Node.Internal (parseVersionFromCommandOutput)
import Wasp.Node.PackageManager (PackageManager (..), bunPackageManager, npmPackageManager, pnpmPackageManager)
import Wasp.SemanticVersion qualified as SV
import Wasp.Util (indent, trim)

-- | Wasp supports any node version equal or greater to this version.
-- | We usually keep this one equal to the latest LTS.
-- NOTE: Don't change Wasp's lowest supported Node version without updating it
-- in all required places. Check /.node-version for the full list.
oldestWaspSupportedNodeVersion :: SV.Version
oldestWaspSupportedNodeVersion = SV.releaseVersion 26 15 1

-- | Wasp supports any version of a package manager equal or greater to this
-- version, and no version of the package managers it doesn't support.
-- We keep it at the oldest version that is still maintained and has the
-- features Wasp uses (e.g. `allowBuilds` in pnpm).
-- NOTE: Keep it in sync with the requirements in
-- web/docs/getting-started/quick-start.md.
oldestWaspSupportedPackageManagerVersion :: PackageManager -> Maybe SV.Version
oldestWaspSupportedPackageManagerVersion packageManager
  | packageManager == npmPackageManager = Just $ SV.releaseVersion 11 11 0
  | packageManager == pnpmPackageManager = Just $ SV.releaseVersion 10 26 0
  | packageManager == bunPackageManager = Just $ SV.releaseVersion 1 4 0
  | otherwise = Nothing

isRangeInWaspSupportedRange :: SV.Range -> Bool
isRangeInWaspSupportedRange range =
  SV.versionBounds range `SV.isSubintervalOf` waspVersionInterval
  where
    waspVersionInterval = SV.versionBounds $ SV.backwardsCompatibleWith oldestWaspSupportedNodeVersion

type VersionCheckResult = Either ErrorMessage ()

type ErrorMessage = String

checkUserNodeMeetsWaspRequirements :: IO VersionCheckResult
checkUserNodeMeetsWaspRequirements = checkUserToolVersion "node" ["--version"] oldestWaspSupportedNodeVersion

-- | Passes for a package manager that Wasp has no minimum version for.
checkUserPackageManagerMeetsWaspRequirements :: PackageManager -> IO VersionCheckResult
checkUserPackageManagerMeetsWaspRequirements packageManager =
  case oldestWaspSupportedPackageManagerVersion packageManager of
    Just oldestSupportedVersion -> checkUserToolVersion packageManager.executableName ["--version"] oldestSupportedVersion
    Nothing -> return $ Right ()

checkUserToolVersion :: String -> [String] -> SV.Version -> IO VersionCheckResult
checkUserToolVersion commandName commandArgs oldestSupportedToolVersion =
  getToolVersionFromCommandOutput commandName commandArgs
    <&> (>>= assertVersionIsSupported)
  where
    assertVersionIsSupported userVersion
      | userVersion >= oldestSupportedToolVersion = Right ()
      | otherwise = Left $ makeVersionMismatchErrorMessage userVersion

    makeVersionMismatchErrorMessage version =
      unlines
        [ "Your " ++ commandName ++ " version does not meet Wasp's requirements!",
          "You are running " ++ commandName ++ " " ++ show version ++ ".",
          "Wasp requires " ++ commandName ++ " version " ++ show oldestSupportedToolVersion ++ " or higher."
        ]

getUserNodeVersion :: IO (Either ErrorMessage SV.Version)
getUserNodeVersion = getToolVersionFromCommandOutput "node" ["--version"]

getUserPackageManagerVersion :: PackageManager -> IO (Either ErrorMessage SV.Version)
getUserPackageManagerVersion packageManager = getToolVersionFromCommandOutput packageManager.executableName ["--version"]

getToolVersionFromCommandOutput :: String -> [String] -> IO (Either ErrorMessage SV.Version)
getToolVersionFromCommandOutput commandName commandArgs = do
  commandOutput <- readCommandOutput commandName commandArgs
  return $ commandOutput >>= parseVersion
  where
    parseVersion = first wrapParseErrorMessage . parseVersionFromCommandOutput

    wrapParseErrorMessage parseErr =
      unlines
        [ "Couldn't read a version from the output of `" ++ fullCommand ++ "`.",
          indent 2 $ trim parseErr,
          "Make sure the `" ++ commandName ++ "` in your PATH is a working installation."
        ]

    fullCommand = unwords $ commandName : commandArgs

readCommandOutput :: String -> [String] -> IO (Either ErrorMessage String)
readCommandOutput commandName commandArgs = do
  commandResult <-
    catchIOError
      (Right <$> readProcessWithExitCode commandName commandArgs "")
      (return . Left . wrapCommandIOErrorMessage . makeIOErrorMessage)
  return $ case commandResult of
    Left procErr -> Left procErr
    Right (ExitFailure exitCode, _, stderr) -> Left $ wrapCommandExitCodeErrorMessage exitCode stderr
    Right (ExitSuccess, stdout, _) -> Right stdout
  where
    makeIOErrorMessage ioErr
      | isDoesNotExistError ioErr = "`" ++ fullCommand ++ "` command not found!"
      | otherwise = show ioErr

    wrapCommandIOErrorMessage innerErr =
      unlines
        [ "Running `" ++ fullCommand ++ "` failed.",
          indent 2 innerErr,
          "Make sure you have `" ++ commandName ++ "` installed and in your PATH."
        ]

    wrapCommandExitCodeErrorMessage exitCode commandErr =
      unlines
        [ "Running `" ++ fullCommand ++ "` failed (exit code " ++ show exitCode ++ "):",
          indent 2 commandErr
        ]

    fullCommand = unwords $ commandName : commandArgs
