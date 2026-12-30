module Wasp.Generator
  ( writeWebAppCode,
    Wasp.Generator.Start.start,
    GeneratedAppDir,
  )
where

import Control.Monad (forM_)
import Data.List.NonEmpty (toList)
import StrongPath (Abs, Dir, Path')
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec qualified as AS
import Wasp.ExternalConfig.Npm.Dependency qualified as D
import Wasp.ExternalConfig.Npm.PackageJson qualified as PJ
import Wasp.Generator.Common (GeneratedAppDir)
import Wasp.Generator.DbGenerator (genDb)
import Wasp.Generator.DockerGenerator (genDockerFiles)
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.Monad
  ( Generator,
    GeneratorError,
    GeneratorWarning (GenericGeneratorWarning),
    logGeneratorWarning,
    runGenerator,
  )
import Wasp.Generator.SdkGenerator (genSdk, waspLibsUsedBySdk)
import Wasp.Generator.ServerGenerator (genServer, waspLibsUsedByServer)
import Wasp.Generator.Setup (SetupGoal, runSetup, setUpGeneratedApp)
import Wasp.Generator.Start qualified
import Wasp.Generator.TypeAugmentationGenerator (genTypeAugmentation)
import Wasp.Generator.Valid (validateExternalConfigsWithAppSpec)
import Wasp.Generator.WaspInfo qualified as WaspInfo
import Wasp.Generator.WaspLibs (genWaspLibs)
import Wasp.Generator.WriteFileDrafts (ChangedGeneratedAppPath, synchronizeFileDraftsWithDisk)
import Wasp.Reporter (Reporter)
import Wasp.Util ((<++>))
import Wasp.Util.IO.Process (WriteOutput)
import Wasp.Util.TextStyle (styleUserProvidedValue)

-- | Generates web app code from given Wasp and writes it to given destination directory.
--   If dstDir does not exist yet, it will be created.
--   If there are any errors returned, that means that generator failed but new code was possibly still written.
--   If no errors were returned, this means generator was successful and generated a new version of the project
--     (regardless of the warnings returned).
--   NOTE(martin): What if there is already smth in the dstDir? It is probably best
--     if we clean it up first? But we don't want this to end up with us deleting stuff
--     from user's machine. Maybe we just overwrite and we are good?
writeWebAppCode :: AppSpec -> Path' Abs (Dir GeneratedAppDir) -> Reporter -> WriteOutput -> [SetupGoal] -> IO ([GeneratorWarning], [GeneratorError], [ChangedGeneratedAppPath])
writeWebAppCode spec dstDir reporter writeJobOutput setupGoals = do
  case validateExternalConfigsWithAppSpec spec of
    validationErrors@(_ : _) -> return ([], validationErrors, [])
    [] -> do
      let (generatorWarnings, generatorResult) = runGenerator $ genApp spec

      case generatorResult of
        Left generatorErrors -> return (generatorWarnings, toList generatorErrors, [])
        Right fileDrafts -> do
          changedGeneratedAppPaths <- synchronizeFileDraftsWithDisk dstDir fileDrafts
          WaspInfo.persist dstDir spec.buildType
          (setupGeneratorWarnings, setupGeneratorErrors) <- runSetup $ setUpGeneratedApp setupGoals spec dstDir reporter writeJobOutput
          return (generatorWarnings ++ setupGeneratorWarnings, setupGeneratorErrors, changedGeneratedAppPaths)

genApp :: AppSpec -> Generator [FileDraft]
genApp spec = do
  warnOverriddenDeps spec

  genServer spec
    <++> genSdk spec
    <++> genDb spec
    <++> genDockerFiles spec
    <++> genTypeAugmentation spec
    <++> genWaspLibs (waspLibsUsedBySdk spec ++ waspLibsUsedByServer spec)

warnOverriddenDeps :: AppSpec -> Generator ()
warnOverriddenDeps spec =
  forM_ overriddenDepNames $ \pkgName ->
    logGeneratorWarning
      $ GenericGeneratorWarning
      $ "Dependency override active for "
        ++ styleUserProvidedValue pkgName
        ++ ". You are using an unsupported version. "
        ++ "Wasp cannot guarantee compatibility."
  where
    overriddenDepNames = D.name <$> PJ.getOverriddenDeps spec.packageJson
