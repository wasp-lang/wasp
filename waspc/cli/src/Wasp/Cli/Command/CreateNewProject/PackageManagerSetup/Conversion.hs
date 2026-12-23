module Wasp.Cli.Command.CreateNewProject.PackageManagerSetup.Conversion
  ( getAllowScriptsPackageNames,
    removeAllowScriptsField,
    addDevEnginesVersion,
    makePnpmWorkspaceFileContent,
    useCommandsOfPackageManager,
  )
where

import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Wasp.Node.PackageManager (PackageManager (..), npmPackageManager)
import Wasp.SemanticVersion qualified as SV

-- The starter templates are written for npm. These turn their npm-specific
-- texts into what another package manager uses.

allowScriptsFieldName :: String
allowScriptsFieldName = "allowScripts"

-- | The packages that `allowScripts` lets run their install scripts.
getAllowScriptsPackageNames :: T.Text -> [String]
getAllowScriptsPackageNames packageJsonText = fromMaybe [] $ do
  Aeson.Object packageJson <- Aeson.decodeStrictText packageJsonText
  Aeson.Object allowScripts <- KM.lookup (Key.fromString allowScriptsFieldName) packageJson
  return [Key.toString packageName | (packageName, Aeson.Bool True) <- KM.toList allowScripts]

-- | Removes npm's `allowScripts` field from the text of a package.json, and
-- leaves the rest of the text as it is. Writing parsed JSON back would
-- reorder the fields.
--
-- It expects the field the way the starter templates have it: a top-level
-- object, each line indented with two spaces. Otherwise it changes nothing.
removeAllowScriptsField :: T.Text -> T.Text
removeAllowScriptsField packageJsonText =
  if isValidJsonWithoutField textWithoutField then textWithoutField else packageJsonText
  where
    textWithoutField = T.unlines $ fromMaybe allLines $ do
      (linesBeforeField, _fieldStartLine : linesFromField) <- Just $ break (fieldStart `T.isPrefixOf`) allLines
      (_fieldBodyLines, fieldEndLine : linesAfterField) <- Just $ break (`elem` [fieldEnd, lastFieldEnd]) linesFromField
      return $
        if fieldEndLine == lastFieldEnd
          then dropTrailingCommaOfLastLine linesBeforeField ++ linesAfterField
          else linesBeforeField ++ linesAfterField

    allLines = T.lines packageJsonText

    fieldStart = T.pack $ "  " ++ show allowScriptsFieldName ++ ": {"
    fieldEnd = "  },"
    -- Without a comma, so the field is the last one of package.json.
    lastFieldEnd = "  }"

    -- The field before the last field ends with a comma, and JSON doesn't
    -- allow one once it is the last field itself.
    dropTrailingCommaOfLastLine [] = []
    dropTrailingCommaOfLastLine textLines = init textLines ++ [fromMaybe (last textLines) $ T.stripSuffix "," $ last textLines]

    isValidJsonWithoutField text = case Aeson.decodeStrictText text of
      Just (Aeson.Object json) -> not $ KM.member (Key.fromString allowScriptsFieldName) json
      _ -> False

-- | Adds the version range of the package manager to the text of a
-- package.json whose `devEngines.packageManager` only names it.
--
-- It expects the name on its own line, indented like in the starter templates.
-- Otherwise it changes nothing.
addDevEnginesVersion :: PackageManager -> SV.Range -> T.Text -> T.Text
addDevEnginesVersion packageManager versionRange = T.replace (nameLine <> "\n") (nameLine <> ",\n" <> versionLine <> "\n")
  where
    nameLine = "      \"name\": " <> T.pack (show packageManager.executableName)
    versionLine = "      \"version\": " <> T.pack (show $ show versionRange)

-- | What `.npmrc` and the `allowScripts` of package.json say in the starter
-- templates, in pnpm's settings.
makePnpmWorkspaceFileContent :: [String] -> String
makePnpmWorkspaceFileContent packagesAllowedToRunScripts =
  unlines $
    [ "# Helps prevent supply chain attacks. In minutes.",
      "minimumReleaseAge: 10080",
      "# Wasp publishes its own packages with each release. Exempt them, so projects",
      "# can install a new Wasp release on the day it comes out.",
      "minimumReleaseAgeExclude:",
      "  - \"@wasp/*\"",
      "# The packages that may run scripts when pnpm installs them.",
      "allowBuilds:"
    ]
      ++ map (\packageName -> "  " ++ show packageName ++ ": true") packagesAllowedToRunScripts
      ++ [ "# pnpm installs the other packages without running their scripts, instead of",
           "# failing.",
           "strictDepBuilds: false"
         ]

-- | The docs of the starter templates name npm's commands.
useCommandsOfPackageManager :: PackageManager -> T.Text -> T.Text
useCommandsOfPackageManager packageManager =
  replaceAll placeholdersWithCommands . replaceAll npmCommandsWithPlaceholders
  where
    replaceAll replacements text = foldl (\text' (old, new) -> T.replace old new text') text replacements

    -- A command of pnpm contains the same command of npm, so replacing one
    -- command after another would replace inside of what's already replaced.
    npmCommandsWithPlaceholders = zip (map (T.pack . fst) commandReplacements) placeholders
    placeholdersWithCommands = zip placeholders (map (T.pack . snd) commandReplacements)
    placeholders = [T.pack $ "\0" ++ show index ++ "\0" | index <- [0 :: Int ..]]

    -- Longer commands first, since they start with the shorter ones.
    commandReplacements =
      [ -- Only npm needs `--` before the arguments of a script.
        (npm ++ " run wasp -- ", name ++ " run wasp "),
        (npm ++ " run ", name ++ " run "),
        (npm ++ " install", name ++ " install")
      ]

    npm = npmPackageManager.executableName
    name = packageManager.executableName
