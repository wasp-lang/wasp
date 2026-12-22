module Wasp.Generator.SdkGenerator
  ( genSdk,
    buildSdk,
    npmDepsForSdk,
    waspLibsUsedBySdk,
  )
where

import Data.Aeson (object)
import Data.Aeson.Types ((.=))
import Data.Maybe (isJust, maybeToList)
import StrongPath (Abs, Dir, Path', relfile, (</>))
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App.Auth qualified as AS.App.Auth
import Wasp.AppSpec.App.Db qualified as AS.Db
import Wasp.AppSpec.Entity qualified as AS.Entity
import Wasp.AppSpec.Util (hasEntities)
import Wasp.AppSpec.Valid (getApp, getLowestNodeVersionUserAllows, isAuthEnabled)
import Wasp.AppSpec.Valid qualified as AS.Valid
import Wasp.ExternalConfig.Npm.Dependency qualified as Npm.Dependency
import Wasp.Generator.Common
  ( GeneratedAppDir,
    makeJsonWithEntityData,
  )
import Wasp.Generator.DbGenerator (getEntitiesForPrismaSchema)
import Wasp.Generator.DbGenerator.Auth qualified as DbAuth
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
import Wasp.Generator.NodeCommand qualified as NodeCommand
import Wasp.Generator.NpmDependencies qualified as N
import Wasp.Generator.SdkGenerator.AuthG (genAuth)
import Wasp.Generator.SdkGenerator.Client.AppG (genClientApp)
import Wasp.Generator.SdkGenerator.Client.AuthG (genClientAuth)
import Wasp.Generator.SdkGenerator.Client.OperationsGenerator qualified as ClientOpsGen
import Wasp.Generator.SdkGenerator.Client.RouterGenerator (genClientRouterApi)
import Wasp.Generator.SdkGenerator.Client.VitePluginG (genVitePlugin)
import Wasp.Generator.SdkGenerator.Common qualified as C
import Wasp.Generator.SdkGenerator.EnvValidation (depsRequiredByEnvValidation, genEnvValidation)
import Wasp.Generator.SdkGenerator.JsImport (extImportToImportJson)
import Wasp.Generator.SdkGenerator.McpG qualified as SdkMcpG
import Wasp.Generator.SdkGenerator.NodeCommands qualified as SdkNodeCommands
import Wasp.Generator.SdkGenerator.Server.AuthG (genServerAuth)
import Wasp.Generator.SdkGenerator.Server.EmailSenderG (depsRequiredByEmail, genEmailSenderApi)
import Wasp.Generator.SdkGenerator.Server.JobGenerator
  ( depsRequiredByJobs,
    genJobsApi,
  )
import Wasp.Generator.SdkGenerator.Server.OAuthG (depsRequiredByOAuth)
import Wasp.Generator.SdkGenerator.Server.OperationsGenerator qualified as ServerOpsGen
import Wasp.Generator.SdkGenerator.ServerApiG (genServerApi)
import Wasp.Generator.SdkGenerator.VirtualUserModules qualified as VUM
import Wasp.Generator.SdkGenerator.WebSocketGenerator (depsRequiredByWebSockets, genWebSockets)
import Wasp.Generator.ServerGenerator.AuthG qualified as AuthG
import Wasp.Generator.ServerGenerator.AuthG qualified as ServerAuthG
import Wasp.Generator.ServerGenerator.Common qualified as Server
import Wasp.Generator.WaspLibs.AvailableLibs qualified as WaspLibs
import Wasp.Generator.WaspLibs.WaspLib (WaspLib)
import Wasp.Generator.WaspLibs.WaspLib qualified as WaspLib
import Wasp.Generator.WebAppGenerator.Common qualified as WebApp
import Wasp.Job qualified as Job
import Wasp.Node.Version qualified as NodeVersion
import Wasp.Project.Db qualified as Db
import Wasp.SemanticVersion.Version qualified as SV
import Wasp.Util (checkExitSuccess, (<++>))
import Wasp.Util.IO.Process (WriteOutput)

buildSdk :: WriteOutput -> Path' Abs (Dir GeneratedAppDir) -> IO (Either String ())
buildSdk writeOutput generatedAppDir = do
  exitCode <-
    Job.run writeOutput . Job.prefixWith Job.Wasp $
      Job.fromProc (NodeCommand.proc sdkRootDir SdkNodeCommands.compileSdk)
        `Job.andThen` Job.fromProc (NodeCommand.proc sdkRootDir SdkNodeCommands.copySdkAssets)

  return $ checkExitSuccess "SDK build" exitCode
  where
    sdkRootDir = generatedAppDir </> C.sdkRootDirInGeneratedAppDir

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
    <++> genServerApi spec
    <++> genWebSockets spec
    <++> SdkMcpG.genMcp spec
    <++> genServerMiddleware
    <++> genClientAuth spec
    <++> genServerAuth spec
    <++> genEmailSenderApi spec
    <++> genJobsApi spec
    <++> genClientRouterApi spec
    <++> genEnvValidation spec
    <++> genClientApp spec
    <++> genVitePlugin spec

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
              "isAuthEnabled" .= isJust maybeUserEntityName,
              "isMcpEnabled" .= AS.Valid.isMcpEnabled spec
            ]
        )
    allEntities = map (makeJsonWithEntityData . AS.Entity.getName) $ AS.getEntities spec
    maybeUserEntityName = AS.refName . AS.App.Auth.userEntity <$> (AS.Valid.getApp spec).auth

genPackageJson :: AppSpec -> Generator FileDraft
genPackageJson spec = do
  return $
    C.mkTmplFdWithData
      [relfile|package.json|]
      ( object
          [ "sdkPackageName" .= C.sdkPackageName,
            "depsChunk" .= N.getDependenciesPackageJsonEntry (npmDepsForSdk spec),
            "devDepsChunk" .= N.getDevDependenciesPackageJsonEntry (npmDepsForSdk spec),
            "peerDepsChunk" .= N.getPeerDependenciesPackageJsonEntry (npmDepsForSdk spec),
            "isMcpEnabled" .= AS.Valid.isMcpEnabled spec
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
            ("@vitejs/plugin-react", "^6.0.3"),
            -- 0.9 needs Vite 8.4.2 or newer, but we support Vite from 8.4.0.
            ("@vitejs/devtools", "^0.8.3 || ^0.9.2")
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
          ],
      -- The SDK imports `vite` at runtime, but it must be the same instance
      -- the user's project uses, so the user's package.json provides it.
      N.peerDependencies =
        Npm.Dependency.fromList
          [ ("vite", show viteVersionRange)
          ]
    }
  where
    waspLibsNpmDeps = WaspLib.makeLocalNpmDepsFromWaspLibs C.libsRootDirFromSdkDir (waspLibsUsedBySdk spec)

waspLibsUsedBySdk :: AppSpec -> [WaspLib]
waspLibsUsedBySdk spec =
  [ WaspLibs.authLib,
    WaspLibs.clientLib,
    WaspLibs.devtoolsLib,
    WaspLibs.sdkCoreLib,
    WaspLibs.serverLib,
    WaspLibs.testUtilsLib,
    WaspLibs.viteSsrLib
  ]
    ++ [WaspLibs.mcpLib | AS.Valid.isMcpEnabled spec]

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
          [ "majorNodeVersion" .= show NodeVersion.oldestWaspSupportedNodeVersion.major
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
    maybePrismaSetupFn = app.db >>= AS.Db.prismaSetupFn
    app = getApp spec

-- | Declares only those virtual user modules that are used by the SDK.
genVirtualUserModulesDeclaration :: AppSpec -> Generator FileDraft
genVirtualUserModulesDeclaration spec =
  return $
    C.mkTmplFdWithData
      [relfile|wasp-user-virtual-modules.d.ts|]
      (VUM.mkVirtualUserModulesDeclarationData spec)
