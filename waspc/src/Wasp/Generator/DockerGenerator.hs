module Wasp.Generator.DockerGenerator
  ( genDockerFiles,
    genDockerfile,
    compileAndRenderDockerfile,
    makeInstallPackageManagerCommand, -- Exported for testing.
  )
where

import Control.Applicative ((<|>))
import Data.Aeson (object, (.=))
import Data.List (find, intercalate)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import StrongPath (File, File', Path', Rel, relfile)
import StrongPath qualified as SP
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.Util (hasEntities)
import Wasp.AppSpec.Valid (getLowestNodeVersionUserAllows)
import Wasp.ExternalConfig.Npm.PackageJson qualified as PJ
import Wasp.Generator.Common
  ( GeneratedAppDir,
    ServerRootDir,
  )
import Wasp.Generator.DbGenerator.Common
  ( PrismaDbSchema,
    dbSchemaFileFromGeneratedAppComponentDir,
  )
import Wasp.Generator.FileDraft (FileDraft (..), createTemplateFileDraft)
import Wasp.Generator.FileDraft.TemplateFileDraft qualified as TmplFD
import Wasp.Generator.Monad (Generator, GeneratorError, runGenerator)
import Wasp.Generator.Templates (TemplatesDir, compileAndRenderTemplate)
import Wasp.Node.PackageManager
  ( PackageManager (..),
    makeInstallCommand,
    makeLockedInstallCommand,
    npmPackageManager,
    showPackageManagerCommand,
  )
import Wasp.Project.WaspNpmPackage (dependsOnDevWaspNpmPackages, devTarballFilePattern)

genDockerFiles :: AppSpec -> Generator [FileDraft]
genDockerFiles spec = sequence [genDockerfile spec, genDockerignore spec]

-- TODO: Inject paths to server and db files/dirs, right now they are hardcoded in the templates.
genDockerfile :: AppSpec -> Generator FileDraft
genDockerfile spec = do
  let dbSchemaFileFromServerDir :: Path' (Rel ServerRootDir) (File PrismaDbSchema) = dbSchemaFileFromGeneratedAppComponentDir
  return $
    createTemplateFileDraft
      ([relfile|Dockerfile|] :: Path' (Rel GeneratedAppDir) File')
      ([relfile|Dockerfile|] :: Path' (Rel TemplatesDir) File')
      ( Just $
          object
            [ "usingPrisma" .= hasEntities spec,
              "dbSchemaFileFromServerDir" .= SP.fromRelFile dbSchemaFileFromServerDir,
              "nodeVersion" .= show (getLowestNodeVersionUserAllows spec),
              "installPackageManagerCommand" .= makeInstallPackageManagerCommand packageManager spec.userPackageJson,
              "optionalInstallInputFiles" .= unwords (makeOptionalCopySource <$> installInputFileNames),
              "installCommand" .= makeInstallCommandForDocker [],
              -- Install scripts can read project files, so the first install
              -- in the Dockerfile, which runs before the code is in place,
              -- skips them.
              "installWithoutScriptsCommand" .= makeInstallCommandForDocker ["--ignore-scripts"],
              "userDockerfile" .= fromMaybe "" spec.userDockerfileContents
            ]
      )
  where
    packageManager = spec.packageManager

    lockfileNames = SP.fromRelFile <$> packageManager.lockfiles

    -- A project that develops Wasp itself has the dev tarballs of the Wasp
    -- npm packages next to its package.json.
    installInputFileNames =
      lockfileNames
        ++ (SP.fromRelFile <$> packageManager.configFiles ++ packageManager.sharedConfigFiles)
        ++ [devTarballFilePattern | dependsOnDevWaspNpmPackages spec.userPackageJson]

    -- Follows the lockfile when the project has one. A project in a workspace
    -- has none of its own, its workspace root does.
    makeInstallCommandForDocker :: [String] -> String
    makeInstallCommandForDocker flags =
      "if "
        ++ intercalate " || " (map (\lockfileName -> "[ -f " ++ lockfileName ++ " ]") lockfileNames)
        ++ "; then "
        ++ unwords (showPackageManagerCommand (makeLockedInstallCommand packageManager) : flags)
        ++ "; else "
        ++ unwords (showPackageManagerCommand (makeInstallCommand packageManager) : flags)
        ++ "; fi"

-- | Installs the version that the project's package.json asks for in its
-- `packageManager` or `devEngines.packageManager` field. Without one, it keeps
-- the npm that the Node.js image comes with, and installs the latest version of
-- the other package managers.
makeInstallPackageManagerCommand :: PackageManager -> PJ.PackageJson -> Maybe String
makeInstallPackageManagerCommand packageManager packageJson =
  case pinnedVersion <|> devEnginesVersionRange of
    -- A range can have characters that mean something else to the shell.
    Just version -> Just $ makeGlobalInstallCommand $ "'" ++ packageManager.executableName ++ "@" ++ version ++ "'"
    Nothing
      | packageManager == npmPackageManager -> Nothing
      | otherwise -> Just $ makeGlobalInstallCommand packageManager.executableName
  where
    makeGlobalInstallCommand packageSpecifier =
      unwords [showPackageManagerCommand (makeInstallCommand npmPackageManager), "--global", packageSpecifier]

    pinnedVersion = packageJson.packageManager >>= getVersionPinnedFor

    devEnginesVersionRange = do
      devEngines <- packageJson.devEngines
      devEnginePackageManager <- find ((== packageManager.executableName) . (.name)) devEngines.packageManager
      devEnginePackageManager.versionRange

    -- The field looks like "pnpm@10.0.0+sha512.abc". The hash of the package
    -- manager's files is optional.
    getVersionPinnedFor :: String -> Maybe String
    getVersionPinnedFor fieldValue = case break (== '@') fieldValue of
      (pinnedName, '@' : versionAndHash)
        | pinnedName == packageManager.executableName -> Just $ takeWhile (/= '+') versionAndHash
      _noVersionForThisPackageManager -> Nothing

-- | Docker fails to copy a file that doesn't exist, unless its name is a
-- pattern. A pattern that matches only this name is the name with a
-- character in square brackets.
makeOptionalCopySource :: FilePath -> String
makeOptionalCopySource fileName = init fileName ++ "[" ++ [last fileName] ++ "]"

genDockerignore :: AppSpec -> Generator FileDraft
genDockerignore _ =
  return $
    createTemplateFileDraft
      ([relfile|.dockerignore|] :: Path' (Rel GeneratedAppDir) File')
      ([relfile|dockerignore|] :: Path' (Rel TemplatesDir) File')
      Nothing

-- | Helper to return what the Dockerfile content will be based on the AppSpec.
compileAndRenderDockerfile :: AppSpec -> IO (Either (NonEmpty GeneratorError) Text)
compileAndRenderDockerfile spec = do
  let (_, generatorResult) = runGenerator $ genDockerfile spec
  case generatorResult of
    Left generatorErrors -> return $ Left generatorErrors
    Right (FileDraftTemplateFd draft) -> do
      content <- compileAndRenderTemplate draft.srcPathInTmplDir (fromMaybe (object []) draft.tmplData)
      return $ Right content
    Right _ -> error "Attempted to display Dockerfile, but it was not a Template FileDraft!"
