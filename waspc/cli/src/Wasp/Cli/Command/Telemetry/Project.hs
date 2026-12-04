{-# LANGUAGE DeriveGeneric #-}

module Wasp.Cli.Command.Telemetry.Project
  ( getWaspProjectPathHash,
    considerSendingData,
    readProjectTelemetryCacheFile,
    getTimeOfLastTelemetryDataSendAttempt,
  )
where

import Control.Monad (void, when)
import Control.Monad.Except (catchError)
import Crypto.Hash (SHA256 (..), hashWith)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy.UTF8 as ByteStringLazyUTF8
import qualified Data.ByteString.UTF8 as ByteStringUTF8
import Data.Functor ((<&>))
import Data.List (intercalate, intersect)
import Data.Maybe (fromJust, fromMaybe)
import qualified Data.Time as T
import GHC.Generics
import qualified Network.HTTP.Simple as HTTP
import StrongPath (Abs, Dir, File', Path')
import qualified StrongPath as SP
import qualified System.Environment as ENV
import qualified System.Info
import Wasp.Cli.Command (Command, require)
import qualified Wasp.Cli.Command.Call as Command.Call
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.Command.Telemetry.Common (TelemetryCacheDir)
import Wasp.Cli.Command.Telemetry.User (UserSignature (..))
import Wasp.Cli.Console (Console (..))
import qualified Wasp.SemanticVersion as SV
import Wasp.Util (checkIfOnCi, ifM, isOlderThanNHours)
import qualified Wasp.Util.IO as IOUtil
import Wasp.Version (getWaspCliNpmPackageVersion)

considerSendingData :: Console -> Path' Abs (Dir TelemetryCacheDir) -> UserSignature -> ProjectHash -> Command.Call.Call -> IO ()
considerSendingData console telemetryCacheDirPath userSignature projectHash cmdCall = do
  projectCache <- readOrCreateProjectTelemetryFile telemetryCacheDirPath projectHash

  let relevantLastSendAttempt = case cmdCall of
        Command.Call.Build -> _lastSendAttemptBuild projectCache
        Command.Call.Deploy _ -> _lastSendAttemptDeploy projectCache
        _ -> _lastSendAttempt projectCache

  shouldSendData <- case relevantLastSendAttempt of
    Nothing -> return True
    Just lastSendAttempt -> isOlderThanNHours 12 lastSendAttempt

  when shouldSendData $ do
    -- NOTE: We record the send attempt on disk *before* actually sending the data.
    --   If we did it after, a slow or failed request (e.g. PostHog being down, or the CLI
    --   aborting the telemetry thread because the main command finished) would leave the
    --   cache unchanged, and we would keep attempting to send on every invocation.
    projectCache' <- newProjectCache projectCache
    writeProjectTelemetryFile telemetryCacheDirPath projectHash projectCache'
    telemetryContext <- getTelemetryContext console
    waspVersion <- getWaspCliNpmPackageVersion
    sendTelemetryData $ getProjectTelemetryData userSignature projectHash waspVersion cmdCall telemetryContext
  where
    newProjectCache :: ProjectTelemetryCache -> IO ProjectTelemetryCache
    newProjectCache currentProjectCache = do
      now <- T.getCurrentTime
      return
        currentProjectCache
          { _lastSendAttempt = Just now,
            _lastSendAttemptBuild = case cmdCall of
              Command.Call.Build -> Just now
              _ -> _lastSendAttemptBuild currentProjectCache,
            _lastSendAttemptDeploy = case cmdCall of
              Command.Call.Deploy _ -> Just now
              _ -> _lastSendAttemptDeploy currentProjectCache
          }

getTelemetryContext :: Console -> IO String
getTelemetryContext console = do
  unwords . filter (not . null)
    <$> sequence
      [ fromMaybe "" <$> ENV.lookupEnv "WASP_TELEMETRY_CONTEXT",
        checkIfOnCi <&> \case True -> "CI"; False -> "",
        -- NOTE(martin): We are not 100% sure how correctly does `hIsTerminalDevice` detect
        --   if shell is non-interactive or not, so let's use this info with regard to that and
        --   revise this in the future once we have more data.
        (console.checkIfOutputIsAttended `catchError` const (return True))
          <&> \case True -> ""; False -> "NON_INTERACTIVE_SHELL"
      ]

-- * Project hash.

newtype ProjectHash = ProjectHash {_projectHashValue :: String} deriving (Show)

getWaspProjectPathHash :: Command ProjectHash
getWaspProjectPathHash = do
  InWaspProject waspRoot <- require
  return . ProjectHash . take 16 . sha256 . SP.toFilePath $ waspRoot
  where
    sha256 :: String -> String
    sha256 = show . hashWith SHA256 . ByteStringUTF8.fromString

-- * Project telemetry cache.

data ProjectTelemetryCache = ProjectTelemetryCache
  { -- Last time we attempted to send telemetry data for this project, for any command.
    _lastSendAttempt :: Maybe T.UTCTime,
    -- Last time we attempted to send telemetry data for this project, for the Build command.
    _lastSendAttemptBuild :: Maybe T.UTCTime,
    -- Last time we attempted to send telemetry data for this project, for the Deploy command.
    _lastSendAttemptDeploy :: Maybe T.UTCTime
  }
  deriving (Generic, Show)

instance Aeson.ToJSON ProjectTelemetryCache

instance Aeson.FromJSON ProjectTelemetryCache

initialCache :: ProjectTelemetryCache
initialCache = ProjectTelemetryCache {_lastSendAttempt = Nothing, _lastSendAttemptBuild = Nothing, _lastSendAttemptDeploy = Nothing}

-- * Project telemetry cache file.

getTimeOfLastTelemetryDataSendAttempt :: ProjectTelemetryCache -> Maybe T.UTCTime
getTimeOfLastTelemetryDataSendAttempt cache =
  maximum [_lastSendAttempt cache, _lastSendAttemptBuild cache, _lastSendAttemptDeploy cache]

readProjectTelemetryCacheFile :: Path' Abs (Dir TelemetryCacheDir) -> ProjectHash -> IO (Maybe ProjectTelemetryCache)
readProjectTelemetryCacheFile telemetryCacheDirPath projectHash =
  ifM
    (IOUtil.doesFileExist projectTelemetryFile)
    parseProjectTelemetryFile
    (return Nothing)
  where
    projectTelemetryFile = getProjectTelemetryFilePath telemetryCacheDirPath projectHash
    parseProjectTelemetryFile = Aeson.decode . ByteStringLazyUTF8.fromString <$> IOUtil.readFile projectTelemetryFile

readOrCreateProjectTelemetryFile :: Path' Abs (Dir TelemetryCacheDir) -> ProjectHash -> IO ProjectTelemetryCache
readOrCreateProjectTelemetryFile telemetryCacheDirPath projectHash = do
  maybeProjectTelemetryCache <- readProjectTelemetryCacheFile telemetryCacheDirPath projectHash
  case maybeProjectTelemetryCache of
    Just cache -> return cache
    Nothing -> writeProjectTelemetryFile telemetryCacheDirPath projectHash initialCache >> return initialCache

writeProjectTelemetryFile :: Path' Abs (Dir TelemetryCacheDir) -> ProjectHash -> ProjectTelemetryCache -> IO ()
writeProjectTelemetryFile telemetryCacheDirPath projectHash cache = do
  IOUtil.writeFile projectTelemetryFile (ByteStringLazyUTF8.toString $ Aeson.encode cache)
  where
    projectTelemetryFile = getProjectTelemetryFilePath telemetryCacheDirPath projectHash

getProjectTelemetryFilePath :: Path' Abs (Dir TelemetryCacheDir) -> ProjectHash -> Path' Abs File'
getProjectTelemetryFilePath telemetryCacheDir (ProjectHash projectHash) =
  telemetryCacheDir SP.</> fromJust (SP.parseRelFile $ "project-" ++ projectHash)

-- * Telemetry data.

data ProjectTelemetryData = ProjectTelemetryData
  { _userSignature :: UserSignature,
    _projectHash :: ProjectHash,
    _waspVersion :: String,
    _os :: String,
    _arch :: String,
    _isBuild :: Bool,
    _deployCmdArgs :: String,
    _context :: String
  }
  deriving (Show)

getProjectTelemetryData :: UserSignature -> ProjectHash -> SV.Version -> Command.Call.Call -> String -> ProjectTelemetryData
getProjectTelemetryData userSignature projectHash waspVersion cmdCall context =
  ProjectTelemetryData
    { _userSignature = userSignature,
      _projectHash = projectHash,
      _waspVersion = show waspVersion,
      _os = System.Info.os,
      _arch = System.Info.arch,
      _isBuild = case cmdCall of
        Command.Call.Build -> True
        _ -> False,
      _deployCmdArgs = case cmdCall of
        Command.Call.Deploy deployCmdArgs -> intercalate ";" $ extractKeyDeployArgs deployCmdArgs
        _ -> "",
      _context = context
    }

-- | To preserve user's privacy, we capture only args (from `wasp deploy ...` cmd)
-- that are from the predefined set of keywords.
-- NOTE: If you update the list of keywords here, make sure to also update them in the official docs
--   on our webpage, under Telemetry.
extractKeyDeployArgs :: [String] -> [String]
extractKeyDeployArgs = intersect ["fly", "railway", "setup", "create-db", "deploy", "cmd", "launch"]

sendTelemetryData :: ProjectTelemetryData -> IO ()
sendTelemetryData telemetryData = do
  let reqBodyJson =
        Aeson.object
          [ -- PostHog api_key is public so it is ok that we have it here.
            "api_key" .= ("CdDd2A0jKTI2vFAsrI9JWm3MqpOcgHz1bMyogAcwsE4" :: String),
            "event" .= ("cli" :: String),
            "properties"
              .= Aeson.object
                [ -- distinct_id is special PostHog value, used as user id.
                  "distinct_id" .= _userSignatureValue (_userSignature telemetryData),
                  -- Following are our custom metrics:
                  "project_hash" .= _projectHashValue (_projectHash telemetryData),
                  "wasp_version" .= _waspVersion telemetryData,
                  "os" .= _os telemetryData,
                  "arch" .= _arch telemetryData,
                  "is_build" .= _isBuild telemetryData,
                  "deploy_cmd_args" .= _deployCmdArgs telemetryData,
                  "context" .= _context telemetryData
                ]
          ]
      request =
        HTTP.setRequestBodyJSON reqBodyJson $
          HTTP.parseRequest_ "POST https://app.posthog.com/capture"
  void $ HTTP.httpNoBody request
