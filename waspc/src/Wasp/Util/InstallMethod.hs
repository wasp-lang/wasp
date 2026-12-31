module Wasp.Util.InstallMethod
  ( getInstallationCommand,
    legacyVersionsNote,
    uninstallationCommand,
  )
where

import Data.Maybe (fromMaybe)
import Wasp.Util.TextStyle (styleLiteral)

getInstallationCommand :: Maybe String -> String
getInstallationCommand version =
  "npm i -g " ++ npmPackageName ++ "@" ++ versionString
  where
    versionString = fromMaybe "latest" version

legacyVersionsNote :: String
legacyVersionsNote = "Wasp versions before " ++ styleLiteral "0.27" ++ " are published under " ++ styleLiteral "@wasp.sh/wasp-cli" ++ " instead."

uninstallationCommand :: String
uninstallationCommand =
  "npm uninstall -g " ++ npmPackageName

npmPackageName :: String
npmPackageName = "@wasp/cli"
