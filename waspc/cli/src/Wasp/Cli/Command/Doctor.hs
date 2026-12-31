module Wasp.Cli.Command.Doctor
  ( doctor,
  )
where

import Control.Monad (forM_, when)
import Control.Monad.Except (ExceptT (ExceptT), runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Either.Extra (eitherToMaybe)
import Data.Functor ((<&>))
import Data.Maybe (catMaybes)
import System.Directory (findExecutable)
import System.IO.Error (tryIOError)
import System.Info qualified
import System.Process (readProcessWithExitCode)
import Wasp.Cli.Command (Command)
import Wasp.Cli.Command.Message (cliWriteLineC)
import Wasp.Node.Version qualified as NodeVersion
import Wasp.SemanticVersion qualified as SV
import Wasp.Util (trim)
import Wasp.Util.Docker qualified as Docker
import Wasp.Util.GitRev (gitRevDescription)
import Wasp.Util.TextStyle (styleLiteral)
import Wasp.Util.TextStyle qualified as TextStyle
import Wasp.Version (waspVersion)

type Check a = ExceptT String IO a

-- | Runs a series of sanity checks on the user's environment and prints a
-- report. It is meant to help users (and us) figure out what might be wrong
-- with their setup.
--
-- It intentionally doesn't require a Wasp project and should never fail the
-- process: each check just reports its own result.
doctor :: Command ()
doctor = do
  cliWriteLineC $ TextStyle.styleStrong "Checking your environment...\n"

  forM_ checks $ \(title, check) -> do
    result <- liftIO $ runExceptT check
    cliWriteLineC $ renderCheckResult title result

{- HLINT ignore checks "Avoid npm and npx" -}

-- | The checks to run, each as a (title, check) pair. A check returns the text
-- to print after the title: `Right` if it succeeded, `Left` if it failed.
checks :: [(String, Check String)]
checks =
  [ ("Wasp", checkWasp),
    ("System", checkSystem),
    ("Node.js", makeToolVersionCheck "node" NodeVersion.oldestWaspSupportedNodeVersion (ExceptT NodeVersion.getUserNodeVersion)),
    ("npm", makeToolVersionCheck "npm" NodeVersion.oldestWaspSupportedNpmVersion (ExceptT NodeVersion.getUserNpmVersion)),
    ("Docker", checkDocker >> return "running")
  ]
  where
    makeToolVersionCheck name minVersion getCurrentVersion =
      checkToolExists name
        >> checkToolVersion minVersion getCurrentVersion
        <&> styleLiteral . show

renderCheckResult :: String -> Either String String -> String
renderCheckResult title result =
  symbol ++ " " ++ title ++ ": " ++ detail
  where
    detail = either id id result
    symbol = case result of
      Right _ -> TextStyle.styleSuccess "[✓]"
      Left _ -> TextStyle.styleError "[✗]"

checkWasp :: Check String
checkWasp = return $ styleLiteral (show waspVersion) ++ gitInfo
  where
    gitInfo = maybe "" (\description -> " (git " ++ styleLiteral description ++ ")") gitRevDescription

checkSystem :: Check String
checkSystem =
  styleLiteral . unwords . filter (not . null) . catMaybes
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
      (const $ styleLiteral "docker" ++ " daemon is not running")
      (ExceptT Docker.checkDockerDaemonConnection)

checkToolVersion :: SV.Version -> Check SV.Version -> Check SV.Version
checkToolVersion minVersion getUserVersion = do
  userVersion <- getUserVersion
  when (userVersion < minVersion) $ do
    throwError $
      styleLiteral (show userVersion) ++ " (Wasp requires at least " ++ styleLiteral (show minVersion) ++ ")"
  return userVersion

checkToolExists :: String -> Check ()
checkToolExists toolName =
  liftIO (findExecutable toolName)
    >>= \case
      Just _ -> return ()
      Nothing -> throwError $ "not found in " ++ styleLiteral "PATH"
