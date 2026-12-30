module Wasp.Node.Version
  ( VersionCheckResult,
    oldestWaspSupportedNpmVersion,
    oldestWaspSupportedNodeVersion,
    nodeTypesVersionRangeMatchingNodeMajor,
    isRangeInWaspSupportedRange,
    checkUserNodeMeetsWaspRequirements,
    checkUserNpmMeetsWaspRequirements,
    getUserNodeVersion,
    getUserNpmVersion,
  )
where

import Data.Bifunctor (first)
import Data.Conduit.Process.Typed (ExitCode (..))
import Data.Functor ((<&>))
import System.IO.Error (catchIOError, isDoesNotExistError)
import System.Process (readProcessWithExitCode)
import Wasp.Node.Internal (parseVersionFromCommandOutput)
import Wasp.SemanticVersion qualified as SV
import Wasp.Util (indent, isBlank, trim)
import Wasp.Util.TextStyle (styleCode, styleLiteral)

-- | Wasp supports any node version equal or greater to this version.
-- | We usually keep this one equal to the latest LTS.
-- NOTE: Don't change Wasp's lowest supported Node version without updating it
-- in all required places. Check /.node-version for the full list.
oldestWaspSupportedNodeVersion :: SV.Version
oldestWaspSupportedNodeVersion = SV.releaseVersion 26 15 1

oldestWaspSupportedNpmVersion :: SV.Version
oldestWaspSupportedNpmVersion = SV.releaseVersion 11 11 0

nodeTypesVersionRangeMatchingNodeMajor :: SV.Version -> SV.Range
nodeTypesVersionRangeMatchingNodeMajor nodeVersion =
  SV.backwardsCompatibleWith $ SV.releaseVersion nodeVersion.major 0 0

isRangeInWaspSupportedRange :: SV.Range -> Bool
isRangeInWaspSupportedRange range =
  SV.versionBounds range `SV.isSubintervalOf` waspVersionInterval
  where
    waspVersionInterval = SV.versionBounds $ SV.backwardsCompatibleWith oldestWaspSupportedNodeVersion

type VersionCheckResult = Either ErrorMessage ()

type ErrorMessage = String

checkUserNodeMeetsWaspRequirements :: IO VersionCheckResult
checkUserNodeMeetsWaspRequirements = checkUserToolVersion "node" ["--version"] oldestWaspSupportedNodeVersion

{- HLINT ignore checkUserNpmMeetsWaspRequirements "Avoid npm and npx" -}

checkUserNpmMeetsWaspRequirements :: IO VersionCheckResult
checkUserNpmMeetsWaspRequirements = checkUserToolVersion "npm" ["--version"] oldestWaspSupportedNpmVersion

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
        [ "Your " ++ styleLiteral commandName ++ " version does not meet Wasp's requirements!",
          "You are running " ++ styleLiteral commandName ++ " " ++ styleLiteral (show version) ++ ".",
          "Wasp requires " ++ styleLiteral commandName ++ " version " ++ styleLiteral (show oldestSupportedToolVersion) ++ " or higher."
        ]

getUserNodeVersion :: IO (Either ErrorMessage SV.Version)
getUserNodeVersion = getToolVersionFromCommandOutput "node" ["--version"]

{- HLINT ignore getUserNpmVersion "Avoid npm and npx" -}

getUserNpmVersion :: IO (Either ErrorMessage SV.Version)
getUserNpmVersion = getToolVersionFromCommandOutput "npm" ["--version"]

getToolVersionFromCommandOutput :: String -> [String] -> IO (Either ErrorMessage SV.Version)
getToolVersionFromCommandOutput commandName commandArgs = do
  commandOutput <- readCommandOutput commandName commandArgs
  return $ commandOutput >>= parseVersion
  where
    parseVersion = first wrapParseErrorMessage . parseVersionFromCommandOutput

    wrapParseErrorMessage parseErr =
      unlines
        [ "Couldn't read a version from the output of " ++ styleCode fullCommand ++ ".",
          indent 2 $ trim parseErr,
          "Make sure the " ++ styleLiteral commandName ++ " in your " ++ styleLiteral "PATH" ++ " is a working installation."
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
      | isDoesNotExistError ioErr = styleCode fullCommand ++ " command not found!"
      | otherwise = show ioErr

    wrapCommandIOErrorMessage innerErr =
      unlines
        [ "Running " ++ styleCode fullCommand ++ " failed.",
          indent 2 innerErr,
          "Make sure you have " ++ styleLiteral commandName ++ " installed and in your " ++ styleLiteral "PATH" ++ "."
        ]

    wrapCommandExitCodeErrorMessage exitCode commandErr
      | isBlank commandErr = "Running " ++ styleCode fullCommand ++ " failed (exit code " ++ styleLiteral (show exitCode) ++ ").\n"
      | otherwise =
          unlines
            [ "Running " ++ styleCode fullCommand ++ " failed (exit code " ++ styleLiteral (show exitCode) ++ "):",
              indent 2 commandErr
            ]

    fullCommand = unwords $ commandName : commandArgs
