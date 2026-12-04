{-# LANGUAGE TypeApplications #-}

module Wasp.Generator.SdkGenerator
  ( genSdk,
    buildSdk,
    buildSdkAndRecordSuccess, -- Exported for testing.
    isSdkBuilt,
    forgetSdkBuild,
    npmDepsForSdk,
  )
where

import Control.Monad (when)
import Data.Aeson (object)
import Data.Aeson.Types ((.=))
import Data.Either (isRight)
import Data.Maybe (isJust, maybeToList)
import StrongPath (Abs, Dir, File', Path', Rel, relfile, (</>))
import Wasp.AppSpec (AppSpec)
import qualified Wasp.AppSpec as AS
import qualified Wasp.AppSpec.App as AS.App
import qualified Wasp.AppSpec.App.Auth as AS.App.Auth
import qualified Wasp.AppSpec.App.Db as AS.Db
import qualified Wasp.AppSpec.Entity as AS.Entity
import Wasp.AppSpec.Util (hasEntities)
import Wasp.AppSpec.Valid (getApp, getLowestNodeVersionUserAllows, isAuthEnabled)
import qualified Wasp.AppSpec.Valid as AS.Valid
import qualified Wasp.ExternalConfig.Npm.Dependency as Npm.Dependency
import Wasp.Generator.Common
  ( GeneratedAppDir,
    makeJsonWithEntityData,
  )
import Wasp.Generator.DbGenerator (getEntitiesForPrismaSchema)
import qualified Wasp.Generator.DbGenerator.Auth as DbAuth
import Wasp.Generator.DepVersions
  ( expressTypesVersionRange,
    expressVersionRange,
    kyVersionRange,
    prismaVersionRange,
    reactDomTypesVersionRange,
    reactDomVersionRange,
    reactQueryVersionRange,
    reactRouterVersionRange,
    reactTypesVersionRange,
    reactVersionRange,
    superjsonVersionRange,
    typescriptVersionRange,
    viteVersionRange,
  )
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.Monad (Generator)
import qualified Wasp.Generator.NodeCommand as NodeCommand
import qualified Wasp.Generator.NpmDependencies as N
import Wasp.Generator.SdkGenerator.AuthG (genAuth)
import Wasp.Generator.SdkGenerator.Client.AppG (genClientApp)
import Wasp.Generator.SdkGenerator.Client.AuthG (genClientAuth)
import Wasp.Generator.SdkGenerator.Client.CrudG (genClientCrudApi)
import qualified Wasp.Generator.SdkGenerator.Client.OperationsGenerator as ClientOpsGen
import Wasp.Generator.SdkGenerator.Client.RouterGenerator (genClientRouterApi)
import Wasp.Generator.SdkGenerator.Client.VitePluginG (genVitePlugins)
import qualified Wasp.Generator.SdkGenerator.Common as C
import Wasp.Generator.SdkGenerator.CrudG (genCrud)
import Wasp.Generator.SdkGenerator.EnvValidation (depsRequiredByEnvValidation, genEnvValidation)
import Wasp.Generator.SdkGenerator.JsImport (extImportToImportJson)
import qualified Wasp.Generator.SdkGenerator.NodeCommands as SdkNodeCommands
import Wasp.Generator.SdkGenerator.Server.AuthG (genServerAuth)
import Wasp.Generator.SdkGenerator.Server.CrudG (genServerCrudApi)
import Wasp.Generator.SdkGenerator.Server.EmailSenderG (depsRequiredByEmail, devDepsRequiredByEmail, genEmailSenderApi)
import Wasp.Generator.SdkGenerator.Server.JobGenerator
  ( depsRequiredByJobs,
    genJobsApi,
  )
import Wasp.Generator.SdkGenerator.Server.OAuthG (depsRequiredByOAuth)
import qualified Wasp.Generator.SdkGenerator.Server.OperationsGenerator as ServerOpsGen
import Wasp.Generator.SdkGenerator.ServerApiG (genServerApi)
import qualified Wasp.Generator.SdkGenerator.VirtualUserModules as VUM
import Wasp.Generator.SdkGenerator.WebSocketGenerator (depsRequiredByWebSockets, genWebSockets)
import qualified Wasp.Generator.ServerGenerator.AuthG as AuthG
import qualified Wasp.Generator.ServerGenerator.AuthG as ServerAuthG
import qualified Wasp.Generator.ServerGenerator.Common as Server
import Wasp.Generator.WaspLibs.AvailableLibs (waspLibs)
import qualified Wasp.Generator.WaspLibs.WaspLib as WaspLib
import qualified Wasp.Generator.WebAppGenerator.Common as WebApp
import qualified Wasp.Job as Job
import qualified Wasp.Node.Version as NodeVersion
import qualified Wasp.Project.Db as Db
import qualified Wasp.SemanticVersion.Version as SV
import Wasp.Util (checkExitSuccess, (<++>))
import qualified Wasp.Util.IO as IOUtil

-- | Compiles the SDK and copies its assets, and records whether it succeeded
-- (see 'isSdkBuilt').
buildSdk :: Path' Abs (Dir GeneratedAppDir) -> IO (Either String ())
buildSdk generatedAppDir = buildSdkAndRecordSuccess runBuild generatedAppDir
  where
    runBuild = do
      exitCode <-
        Job.run . Job.prefixWith Job.Wasp $
          Job.fromProc (NodeCommand.proc sdkRootDir SdkNodeCommands.compileSdk)
            `Job.andThen` Job.fromProc (NodeCommand.proc sdkRootDir SdkNodeCommands.copySdkAssets)
      return $ checkExitSuccess "SDK build" exitCode

    sdkRootDir = generatedAppDir </> C.sdkRootDirInGeneratedAppDir

-- | Runs the given SDK build, and records that the SDK is built if it succeeds.
buildSdkAndRecordSuccess :: IO (Either String ()) -> Path' Abs (Dir GeneratedAppDir) -> IO (Either String ())
buildSdkAndRecordSuccess build generatedAppDir = do
  -- We forget the previous build first, so if this one fails or gets interrupted,
  -- the next compile builds the SDK again (and reports its errors again).
  forgetSdkBuild generatedAppDir
  result <- build
  when (isRight result) $
    IOUtil.writeFile (generatedAppDir </> sdkBuildRecordFileInGeneratedAppDir) ""
  return result

-- | Whether the SDK's last build succeeded, and 'forgetSdkBuild' wasn't called since.
--
-- The record lives in the SDK's output dir, so deleting the output also
-- forgets the build.
isSdkBuilt :: Path' Abs (Dir GeneratedAppDir) -> IO Bool
isSdkBuilt generatedAppDir = IOUtil.doesFileExist $ generatedAppDir </> sdkBuildRecordFileInGeneratedAppDir

-- | Makes the next compile build the SDK again. Call it whenever something the
-- SDK build depends on changes.
forgetSdkBuild :: Path' Abs (Dir GeneratedAppDir) -> IO ()
forgetSdkBuild generatedAppDir = IOUtil.deleteFileIfExists $ generatedAppDir </> sdkBuildRecordFileInGeneratedAppDir

sdkBuildRecordFileInGeneratedAppDir :: Path' (Rel GeneratedAppDir) File'
sdkBuildRecordFileInGeneratedAppDir = C.sdkRootDirInGeneratedAppDir </> [relfile|dist/.wasp-build-succeeded|]

genSdk :: AppSpec -> Generator [FileDraft]
genSdk spec =
  sequence
    [ C.genFileCopy [relfile|wasp-ssr.d.ts|],
      C.genFileCopy [relfile|vite-env.d.ts|],
      C.genFileCopy [relfile|prisma-runtime-library.d.ts|],
      C.genFileCopy [relfile|scripts/copy-assets.js|],
      C.genFileCopy [relfile|types/index.ts|],
      C.genFileCopy [relfile|types/register.ts|],
      C.genFileCopy [relfile|api/index.ts|],
      C.genFileCopy [relfile|serialization/index.ts|],
      C.genFileCopy [relfile|errors/index.ts|],
      C.genFileCopy [relfile|server/index.ts|],
      C.genFileCopy [relfile|server/errors/index.ts|],
      C.genFileCopy [relfile|client/index.ts|],
      C.genFileCopy [relfile|client/test/index.ts|],
      C.genFileCopy [relfile|test/index.ts|],
      genClientConfigFile,
      genServerConfigFile spec,
      genTsConfigJson,
      genServerUtils spec,
      genServerExportedTypesDir,
      genPackageJson spec,
      genServerDbClient spec,
      genVirtualUserModulesDeclaration spec
    ]
    <++> ServerOpsGen.genOperations spec
    <++> ClientOpsGen.genOperations spec
    <++> genAuth spec
    <++> genEntitiesAndServerTypesDirs spec
    <++> genCoreSerializationDir spec
    <++> genCrud spec
    <++> genServerApi spec
    <++> genWebSockets spec
    <++> genServerMiddleware
    <++> genClientAuth spec
    <++> genServerAuth spec
    <++> genServerCrudApi spec
    <++> genClientCrudApi spec
    <++> genEmailSenderApi spec
    <++> genJobsApi spec
    <++> genClientRouterApi spec
    <++> genEnvValidation spec
    <++> genClientApp spec
    <++> genVitePlugins spec

genEntitiesAndServerTypesDirs :: AppSpec -> Generator [FileDraft]
genEntitiesAndServerTypesDirs spec =
  return
    [ entitiesIndexFileDraft,
      taggedEntitiesFileDraft,
      typesIndexFileDraft
    ]
  where
    entitiesIndexFileDraft =
      C.mkTmplFdWithData
        [relfile|entities/index.ts|]
        ( object
            [ "entities" .= allEntities,
              "isAuthEnabled" .= isJust maybeUserEntityName,
              "authEntityName" .= DbAuth.authEntityName,
              "authIdentityEntityName" .= DbAuth.authIdentityEntityName
            ]
        )
    taggedEntitiesFileDraft =
      C.mkTmplFdWithData
        [relfile|server/_types/taggedEntities.ts|]
        (object ["entities" .= allEntities])
    typesIndexFileDraft =
      C.mkTmplFdWithData
        [relfile|server/_types/index.ts|]
        ( object
            [ "entities" .= allEntities,
              "isAuthEnabled" .= isJust maybeUserEntityName
            ]
        )
    allEntities = map (makeJsonWithEntityData . AS.Entity.getName) $ AS.getEntities spec
    maybeUserEntityName = AS.refName . AS.App.Auth.userEntity <$> AS.App.auth (AS.Valid.getApp spec)

genPackageJson :: AppSpec -> Generator FileDraft
genPackageJson spec = do
  return $
    C.mkTmplFdWithData
      [relfile|package.json|]
      ( object
          [ "sdkPackageName" .= C.sdkPackageName,
            "depsChunk" .= N.getDependenciesPackageJsonEntry (npmDepsForSdk spec),
            "devDepsChunk" .= N.getDevDependenciesPackageJsonEntry (npmDepsForSdk spec),
            "peerDepsChunk" .= N.getPeerDependenciesPackageJsonEntry (npmDepsForSdk spec)
          ]
      )

npmDepsForSdk :: AppSpec -> N.NpmDepsForPackage
npmDepsForSdk spec =
  N.NpmDepsForPackage
    { N.dependencies =
        Npm.Dependency.fromList
          [ ("@prisma/client", show prismaVersionRange),
            ("prisma", show prismaVersionRange),
            ("express", show expressVersionRange),
            ("ky", show kyVersionRange),
            ("react", show reactVersionRange),
            ("react-dom", show reactDomVersionRange),
            ("@tanstack/react-query", show reactQueryVersionRange),
            ("react-router", show reactRouterVersionRange),
            ("react-hook-form", "^7.45.4"),
            ("superjson", show superjsonVersionRange),
            ("@vitejs/plugin-react", "^6.0.3")
          ]
          ++ depsRequiredByOAuth spec
          ++ ServerAuthG.depsRequiredByAuth spec
          ++ depsRequiredByEmail spec
          ++ depsRequiredByWebSockets spec
          ++ depsRequiredByJobs spec
          ++ depsRequiredByEnvValidation
          ++ waspLibsNpmDeps,
      N.devDependencies =
        Npm.Dependency.fromList
          [ -- Should @types/* go into their package.json?
            ("typescript", show typescriptVersionRange),
            ("@types/express", show expressTypesVersionRange),
            ("@types/express-serve-static-core", show expressTypesVersionRange),
            ("@types/node", show $ NodeVersion.nodeTypesVersionRangeMatchingNodeMajor $ getLowestNodeVersionUserAllows spec),
            ("@types/react", show reactTypesVersionRange),
            ("@types/react-dom", show reactDomTypesVersionRange)
          ]
          ++ devDepsRequiredByEmail spec,
      -- The SDK imports `vite` at runtime, but it must be the same instance
      -- the user's project uses, so the user's package.json provides it.
      N.peerDependencies =
        Npm.Dependency.fromList
          [ ("vite", show viteVersionRange)
          ]
    }
  where
    waspLibsNpmDeps = map (WaspLib.makeLocalNpmDepFromWaspLib C.libsRootDirFromSdkDir) waspLibs

genClientConfigFile :: Generator FileDraft
genClientConfigFile =
  return $ C.mkTmplFdWithData [relfile|client/config.ts|] tmplData
  where
    tmplData =
      object
        [ "serverUrlEnvVarName" .= WebApp.serverUrlEnvVarName
        ]

genCoreSerializationDir :: AppSpec -> Generator [FileDraft]
genCoreSerializationDir spec =
  return $
    C.mkTmplFdWithData [relfile|core/serialization/index.ts|] tmplData
      : maybeToList prismaSerializationFile
  where
    tmplData =
      object
        [ "entitiesExist" .= entitiesExist
        ]

    prismaSerializationFile
      | entitiesExist = Just $ C.mkTmplFd [relfile|core/serialization/prisma.ts|]
      | otherwise = Nothing

    entitiesExist = hasEntities spec

genServerConfigFile :: AppSpec -> Generator FileDraft
genServerConfigFile spec = return $ C.mkTmplFdWithData [relfile|server/config.ts|] tmplData
  where
    tmplData =
      object
        [ "isAuthEnabled" .= isAuthEnabled spec,
          "clientUrlEnvVarName" .= Server.clientUrlEnvVarName,
          "serverUrlEnvVarName" .= Server.serverUrlEnvVarName,
          "jwtSecretEnvVarName" .= AuthG.jwtSecretEnvVarName,
          "databaseUrlEnvVarName" .= Db.databaseUrlEnvVarName
        ]

-- todo(filip): remove this duplication, we have almost the same thing in the
-- ServerGenerator.
genTsConfigJson :: Generator FileDraft
genTsConfigJson = do
  return $
    C.mkTmplFdWithData
      [relfile|tsconfig.json|]
      ( object
          [ "majorNodeVersion" .= show (SV.major NodeVersion.oldestWaspSupportedNodeVersion)
          ]
      )

-- todo(filip): consider reorganizing/splitting the file.

genServerUtils :: AppSpec -> Generator FileDraft
genServerUtils spec =
  return $ C.mkTmplFdWithData [relfile|server/utils.ts|] tmplData
  where
    tmplData = object ["isAuthEnabled" .= (isAuthEnabled spec :: Bool)]

genServerExportedTypesDir :: Generator FileDraft
genServerExportedTypesDir = C.genFileCopy [relfile|server/types/index.ts|]

genServerMiddleware :: Generator [FileDraft]
genServerMiddleware =
  sequence
    [C.genFileCopy [relfile|server/middleware/index.ts|]]

genServerDbClient :: AppSpec -> Generator FileDraft
genServerDbClient spec = do
  areThereAnyEntitiesDefined <- not . null <$> getEntitiesForPrismaSchema spec
  let tmplData =
        object
          [ "areThereAnyEntitiesDefined" .= areThereAnyEntitiesDefined,
            "prismaSetupFn" .= extImportToImportJson maybePrismaSetupFn
          ]

  return $
    C.mkTmplFdWithData
      [relfile|server/dbClient.ts|]
      tmplData
  where
    maybePrismaSetupFn = AS.App.db app >>= AS.Db.prismaSetupFn
    app = getApp spec

-- | Declares only those virtual user modules that are used by the SDK.
genVirtualUserModulesDeclaration :: AppSpec -> Generator FileDraft
genVirtualUserModulesDeclaration spec =
  return $
    C.mkTmplFdWithData
      [relfile|wasp-user-virtual-modules.d.ts|]
      (VUM.mkVirtualUserModulesDeclarationData spec)
