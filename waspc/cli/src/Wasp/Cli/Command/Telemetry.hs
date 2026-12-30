module Wasp.Cli.Command.Telemetry
  ( considerSendingData,
    telemetry,
  )
where

import Control.Monad (unless, when)
import Control.Monad.Except (catchError, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Foldable (for_)
import Data.Maybe (isJust)
import StrongPath qualified as SP
import System.Environment qualified as ENV
import Wasp.Cli.Command (Command, getConsole, singleProblemError)
import Wasp.Cli.Command.Call qualified as Command.Call
import Wasp.Cli.Command.Message (cliSendMessageC)
import Wasp.Cli.Command.Telemetry.Common (ensureTelemetryCacheDirExists)
import Wasp.Cli.Command.Telemetry.Project qualified as TlmProject
import Wasp.Cli.Command.Telemetry.User qualified as TlmUser
import Wasp.Message qualified as Msg
import Wasp.Util.TextStyle (styleLiteral, styleUserProvidedValue)
import Wasp.Util.TextStyle qualified as TextStyle

isTelemetryDisabled :: IO Bool
isTelemetryDisabled = isJust <$> ENV.lookupEnv "WASP_TELEMETRY_DISABLE"

-- | Prints basic information about the status of telemetry.
telemetry :: Command ()
telemetry = do
  telemetryDisabled <- liftIO isTelemetryDisabled
  cliSendMessageC
    $ Msg.Info
    $ "Telemetry is currently: "
      <> ( if telemetryDisabled
             then styleDisabled "DISABLED"
             else styleEnabled "ENABLED"
         )

  unless telemetryDisabled $ do
    telemetryCacheDirPath <- liftIO ensureTelemetryCacheDirExists
    cliSendMessageC $ Msg.Info $ "Telemetry cache directory: " ++ styleUserProvidedValue (SP.toFilePath telemetryCacheDirPath)

    maybeProjectHash <- (Just <$> TlmProject.getWaspProjectPathHash) `catchError` const (return Nothing)
    for_ maybeProjectHash $ \projectHash -> do
      maybeProjectCache <- liftIO $ TlmProject.readProjectTelemetryCacheFile telemetryCacheDirPath projectHash
      for_ maybeProjectCache $ \projectCache -> do
        let maybeTimeOfLastSendAttempt = TlmProject.getTimeOfLastTelemetryDataSendAttempt projectCache
        for_ maybeTimeOfLastSendAttempt $ \timeOfLastSendAttempt -> do
          cliSendMessageC $ Msg.Info $ "Last time we attempted to send telemetry data for this project: " ++ styleLiteral (show timeOfLastSendAttempt)

  cliSendMessageC $ Msg.Info $ "Our telemetry is anonymized and very limited in its scope: check " ++ styleLiteral "https://wasp.sh/docs/telemetry" ++ " for more details."
  where
    styleDisabled = TextStyle.applyStyles [TextStyle.Red]
    styleEnabled = TextStyle.applyStyles [TextStyle.Green]

-- | Sends telemetry data about the current Wasp project, if conditions are met.
-- If we are not in the Wasp project at the moment, nothing happens.
-- If we already attempted to send telemetry data for this project in the last 12 hours, nothing happens.
-- If env var WASP_TELEMETRY_DISABLE is set, nothing happens.
considerSendingData :: Command.Call.Call -> Command ()
considerSendingData cmdCall = (`catchError` const (return ())) $ do
  telemetryDisabled <- liftIO isTelemetryDisabled
  when telemetryDisabled $ throwError $ singleProblemError "Telemetry failed" "Telemetry disabled by user."

  telemetryCacheDirPath <- liftIO ensureTelemetryCacheDirExists

  userSignature <- liftIO $ TlmUser.obtainUserSignature telemetryCacheDirPath

  maybeProjectHash <- (Just <$> TlmProject.getWaspProjectPathHash) `catchError` const (return Nothing)
  console <- getConsole
  for_ maybeProjectHash $ \projectHash -> do
    liftIO $ TlmProject.considerSendingData console telemetryCacheDirPath userSignature projectHash cmdCall
