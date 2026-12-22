{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Replace case with maybe" #-}

module Wasp.Generator.ServerGenerator
  ( genServer,
    operationsRouteInRootRouter,
    npmDepsForServer,
    npmDepsFromWasp,
    waspLibsUsedByServer,

    -- * Exported for testing only
    genDotEnv,
  )
where

import Data.Aeson (object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Text qualified as Aeson.Text
import Data.Maybe (fromMaybe, isJust)
import StrongPath
  ( Dir,
    File,
    File',
    Path,
    Path',
    Posix,
    Rel,
    reldirP,
    relfile,
    (</>),
  )
import StrongPath qualified as SP
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App.Server qualified as AS.App.Server
import Wasp.AppSpec.Util (isPgBossJobExecutorUsed)
import Wasp.AppSpec.Util qualified as AS.Util
import Wasp.AppSpec.Valid (getApp, getLowestNodeVersionUserAllows, isAuthEnabled, isMcpEnabled)
import Wasp.Env (envVarsToDotEnvContent)
import Wasp.ExternalConfig.Npm.Dependency qualified as Npm.Dependency
import Wasp.Generator.Common (ServerRootDir)
import Wasp.Generator.DepVersions
  ( dotenvVersionRange,
    expressTypesVersionRange,
    expressVersionRange,
    superjsonVersionRange,
    typescriptVersionRange,
  )
import Wasp.Generator.FileDraft (FileDraft, createTextFileDraft)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.NodeCommand qualified as NodeCommand
import Wasp.Generator.NpmDependencies (NpmDepsForPackage (peerDependencies))
import Wasp.Generator.NpmDependencies qualified as N
import Wasp.Generator.NpmWorkspaces (serverPackageName)
import Wasp.Generator.ServerGenerator.ApiRoutesG (genApis)
import Wasp.Generator.ServerGenerator.Auth.OAuthAuthG (waspLibsRequiredByOAuth)
import Wasp.Generator.ServerGenerator.AuthG (genAuth)
import Wasp.Generator.ServerGenerator.Common qualified as C
import Wasp.Generator.ServerGenerator.Db.Seed (genDbSeed)
import Wasp.Generator.ServerGenerator.JobGenerator (genJobs)
import Wasp.Generator.ServerGenerator.JsImport (extImportToImportJson, getAliasedJsImportStmtAndIdentifier)
import Wasp.Generator.ServerGenerator.McpG (genMcp, mcpAppRouteInRootRouter)
import Wasp.Generator.ServerGenerator.NodeCommands qualified as ServerNodeCommands
import Wasp.Generator.ServerGenerator.OperationsG (genOperations)
import Wasp.Generator.ServerGenerator.OperationsRoutesG (genOperationsRoutes)
import Wasp.Generator.ServerGenerator.VirtualUserModulesPluginG (genVirtualUserModulesPlugin)
import Wasp.Generator.ServerGenerator.WebSocketG (depsRequiredByWebSockets, genWebSockets, mkWebSocketFnImport)
import Wasp.Generator.WaspLibs.AvailableLibs qualified as WaspLibs
import Wasp.Generator.WaspLibs.WaspLib (WaspLib)
import Wasp.Generator.WaspLibs.WaspLib qualified as WaspLib
import Wasp.Node.Version qualified as NodeVersion
import Wasp.Project.Common (SrcTsConfigFile, WaspProjectDir, waspProjectDirFromGeneratedAppComponentDir)
import Wasp.SemanticVersion qualified as SV
import Wasp.Util ((<++>))

genServer :: AppSpec -> Generator [FileDraft]
genServer spec =
  sequence
    [ genFileCopy [relfile|README.md|],
      genFileCopy [relfile|rollup.config.js|],
      genFileCopy $ C.asTmplFile $ SP.castFile ServerNodeCommands.loadDotEnvFileInServerRootDir,
      genFileCopy [relfile|src/createRollupBundle.js|],
      genPrepareProduction spec,
      genVirtualUserModulesPlugin spec,
      genTsConfigJson spec,
      genPackageJson spec,
      genGitignore
    ]
    <++> genNpmrc spec
    <++> genSrcDir spec
    <++> genDotEnv spec
    <++> genJobs spec
    <++> genApis spec
  where
    genFileCopy = return . C.mkTmplFd

genDotEnv :: AppSpec -> Generator [FileDraft]
-- Don't generate .env if we are building for production, since .env is to be used only for
-- development.
genDotEnv spec | AS.isProduction spec = return []
genDotEnv spec =
  return
    [ createTextFileDraft
        (C.serverRootDirInGeneratedAppDir </> dotEnvInServerRootDir)
        (envVarsToDotEnvContent spec.devEnvVarsServer)
    ]

dotEnvInServerRootDir :: Path' (Rel ServerRootDir) File'
dotEnvInServerRootDir = [relfile|.env|]

genTsConfigJson :: AppSpec -> Generator FileDraft
genTsConfigJson spec = do
  return $
    C.mkTmplFdWithDstAndData
      (C.asTmplFile [relfile|tsconfig.json|])
      (C.asServerFile [relfile|tsconfig.json|])
      ( Just $
          object
            [ "majorNodeVersion" .= show NodeVersion.oldestWaspSupportedNodeVersion.major,
              "srcTsConfigPath" .= SP.fromRelFile srcTsConfigPath
            ]
      )
  where
    srcTsConfigPath :: Path' (Rel C.ServerRootDir) (File SrcTsConfigFile) =
      waspProjectDirFromGeneratedAppComponentDir </> spec.srcTsConfigPath

genPackageJson :: AppSpec -> Generator FileDraft
genPackageJson spec =
  return $
    C.mkTmplFdWithDstAndData
      (C.asTmplFile [relfile|package.json|])
      (C.asServerFile [relfile|package.json|])
      ( Just $
          object
            [ "packageName" .= serverPackageName,
              "depsChunk" .= N.getDependenciesPackageJsonEntry serverDeps,
              "devDepsChunk" .= N.getDevDependenciesPackageJsonEntry serverDeps,
              "serverBundleCommand" .= serverBundleCommand,
              "devServerStartCommand" .= devServerStartCommand,
              "nodeVersionRange" .= (">=" <> show NodeVersion.oldestWaspSupportedNodeVersion),
              "startProductionScript"
                .= ( (if runsMigrationsOnStart spec then "npm run db-migrate-prod && " else "")
                       ++ "NODE_ENV=production npm run start"
                   )
            ]
      )
  where
    serverDeps = npmDepsForServer spec

    -- npm scripts run from the server dir.
    serverBundleCommand =
      NodeCommand.toShellCommand ServerNodeCommands.typeCheckServer <> " && " <> NodeCommand.toShellCommand ServerNodeCommands.bundleServer
    devServerStartCommand =
      NodeCommand.toShellCommandFrom waspProjectDirFromServerDir ServerNodeCommands.runServer
    waspProjectDirFromServerDir :: Path' (Rel C.ServerRootDir) (Dir WaspProjectDir) =
      waspProjectDirFromGeneratedAppComponentDir

npmDepsForServer :: AppSpec -> N.NpmDepsForPackage
npmDepsForServer spec =
  registryNpmDeps {N.dependencies = registryNpmDeps.dependencies ++ waspLibsNpmDeps}
  where
    registryNpmDeps = N.mergeWaspAndUserDeps (npmDepsFromWasp spec) (N.getUserNpmDepsForPackage spec)
    waspLibsNpmDeps = WaspLib.makeLocalNpmDepsFromWaspLibs C.libsRootDirFromServerDir (waspLibsUsedByServer spec)

waspLibsUsedByServer :: AppSpec -> [WaspLib]
waspLibsUsedByServer spec =
  waspLibsRequiredByOAuth spec
    ++ [WaspLibs.mcpLib | isMcpEnabled spec]

npmDepsFromWasp :: AppSpec -> N.NpmDepsFromWasp
npmDepsFromWasp spec =
  N.NpmDepsFromWasp $
    N.NpmDepsForPackage
      { N.dependencies =
          Npm.Dependency.fromList
            [ ("cookie-parser", "~1.4.7"),
              ("cors", "^2.8.5"),
              ("express", show expressVersionRange),
              ("morgan", "~1.12.1"),
              ("dotenv", show dotenvVersionRange),
              ("helmet", "^6.0.0"),
              ("superjson", show superjsonVersionRange)
            ]
            ++ depsRequiredByWebSockets spec,
        N.devDependencies =
          Npm.Dependency.fromList
            [ -- TODO: Allow users to choose whether they want to use TypeScript
              -- in their projects and install these dependencies accordingly.
              ("typescript", show typescriptVersionRange),
              ("@types/express", show expressTypesVersionRange),
              ("@types/express-serve-static-core", show expressTypesVersionRange),
              ("@types/node", show $ NodeVersion.nodeTypesVersionRangeMatchingNodeMajor $ getLowestNodeVersionUserAllows spec),
              ("@tsconfig/node" <> majorNodeVersionStr, "latest"),
              ("@types/cors", "^2.8.5"),
              ("rollup", "^4.69.3"),
              ("rollup-plugin-esbuild", "^6.1.1"),
              ("@rollup/plugin-node-resolve", "^16.0.0"),
              -- Used by `prepareProduction.ts` when building the Docker image.
              ("nf3", "0.4.2")
            ],
        peerDependencies = []
      }
  where
    majorNodeVersionStr = show (getLowestNodeVersionUserAllows spec).major

genNpmrc :: AppSpec -> Generator [FileDraft]
genNpmrc spec
  -- We only use `.npmrc` to force `npm` to error out if the Node.js version is incompatible.
  --
  -- In dev mode, we already check the Node.js version ourselves before running any `npm` commands,
  -- so we don't need this there.
  --
  -- We do expect users to manually go into the generated directories when bundling the built output.
  -- So we do add the `.npmrc` there to help them avoid using an incompatible Node.js version.
  | AS.isProduction spec =
      return
        [ C.mkTmplFdWithDstAndData
            (C.asTmplFile [relfile|npmrc|])
            (C.asServerFile [relfile|.npmrc|])
            Nothing
        ]
  | otherwise =
      return []

genGitignore :: Generator FileDraft
genGitignore =
  return $
    C.mkTmplFdWithDstAndData
      (C.asTmplFile [relfile|gitignore|])
      (C.asServerFile [relfile|.gitignore|])
      Nothing

genPrepareProduction :: AppSpec -> Generator FileDraft
genPrepareProduction spec =
  return $
    C.mkTmplFdWithData
      [relfile|prepareProduction.ts|]
      ( Just $
          object
            [ "traceDeps" .= Aeson.Text.encodeToLazyText traceDeps,
              "runsMigrations" .= Aeson.Text.encodeToLazyText (runsMigrationsOnStart spec)
            ]
      )
  where
    traceDeps = fromMaybe [] $ (getApp spec).server >>= AS.App.Server.traceDeps

-- | The server runs DB migrations on start when the app has entities.
runsMigrationsOnStart :: AppSpec -> Bool
runsMigrationsOnStart = AS.Util.hasEntities

genSrcDir :: AppSpec -> Generator [FileDraft]
genSrcDir spec =
  sequence
    [ genFileCopy [relfile|app.js|],
      genUncaughtErrorsTs spec,
      genServerJs spec
    ]
    <++> genRoutesDir spec
    <++> genViewsDir spec
    <++> genOperationsRoutes spec
    <++> genOperations spec
    <++> genAuth spec
    <++> genDbSeed spec
    <++> genMiddleware spec
    <++> genWebSockets spec
    <++> genMcp spec
  where
    genFileCopy = return . C.mkSrcTmplFd

genUncaughtErrorsTs :: AppSpec -> Generator FileDraft
genUncaughtErrorsTs spec =
  return $
    C.mkTmplFdWithDstAndData
      (C.asTmplFile [relfile|src/uncaughtErrors.ts|])
      (C.asServerFile [relfile|src/uncaughtErrors.ts|])
      (Just $ object ["onErrorFn" .= extImportToImportJson relPathToServerSrcDir maybeOnErrorJsFunction])
  where
    maybeOnErrorJsFunction = AS.App.Server.onError =<< (getApp spec).server

    relPathToServerSrcDir :: Path Posix (Rel importLocation) (Dir C.ServerSrcDir)
    relPathToServerSrcDir = [reldirP|./|]

genServerJs :: AppSpec -> Generator FileDraft
genServerJs spec =
  return $
    C.mkTmplFdWithDstAndData
      (C.asTmplFile [relfile|src/server.ts|])
      (C.asServerFile [relfile|src/server.ts|])
      ( Just $
          object
            [ "setupFn" .= extImportToImportJson relPathToServerSrcDir maybeSetupJsFunction,
              "isPgBossJobExecutorUsed" .= isPgBossJobExecutorUsed spec,
              "userWebSocketFn" .= mkWebSocketFnImport maybeWebSocket [reldirP|./|]
            ]
      )
  where
    maybeSetupJsFunction = AS.App.Server.setupFn =<< (getApp spec).server
    maybeWebSocket = (getApp spec).webSocket

    relPathToServerSrcDir :: Path Posix (Rel importLocation) (Dir C.ServerSrcDir)
    relPathToServerSrcDir = [reldirP|./|]

genRoutesDir :: AppSpec -> Generator [FileDraft]
genRoutesDir spec =
  -- TODO(martin): We will probably want to extract "routes" path here same as we did with "src", to avoid hardcoding,
  -- but I did not bother with it yet since it is used only here for now.
  sequence [genRoutesIndex spec]

genRoutesIndex :: AppSpec -> Generator FileDraft
genRoutesIndex spec =
  return $
    C.mkTmplFdWithDstAndData
      (C.asTmplFile [relfile|src/routes/index.js|])
      (C.asServerFile [relfile|src/routes/index.js|])
      (Just tmplData)
  where
    tmplData =
      object
        [ "operationsRouteInRootRouter" .= (operationsRouteInRootRouter :: String),
          "upRouteInRootRouter" .= (upRouteInRootRouter :: String),
          "isAuthEnabled" .= (isAuthEnabled spec :: Bool),
          "areThereAnyCustomApiRoutes" .= (not . null $ AS.getApis spec),
          "isDevelopment" .= (AS.isDevelopment spec :: Bool),
          "appName" .= (app.name :: String),
          "isMcpEnabled" .= isMcpEnabled spec,
          "mcpAppRouteInRootRouter" .= mcpAppRouteInRootRouter
        ]
    app = getApp spec

operationsRouteInRootRouter :: String
operationsRouteInRootRouter = "operations"

-- | Since our health check is just a simple liveness check,
-- we use the same @/up@ route that Rails and Laravel use.
--
-- Health checks (@/health@ route) are much more complex,
-- so we let users handle it themselves.
upRouteInRootRouter :: String
upRouteInRootRouter = "up"

genViewsDir :: AppSpec -> Generator [FileDraft]
genViewsDir spec
  | AS.isProduction spec = return []
  | otherwise =
      sequence
        [ genFileCopy [relfile|views/wrong-port.ts|]
        ]
  where
    genFileCopy = return . C.mkSrcTmplFd

genMiddleware :: AppSpec -> Generator [FileDraft]
genMiddleware spec =
  sequence
    [ return $ C.mkTmplFd [relfile|src/middleware/index.ts|],
      return $ C.mkTmplFdWithData [relfile|src/middleware/globalMiddleware.ts|] (Just tmplData),
      genOperationsMiddleware spec
    ]
  where
    tmplData =
      object
        [ "globalMiddlewareConfigFn" .= globalMiddlewareConfigFnTmplData
        ]

    globalMiddlewareConfigFnTmplData :: Aeson.Value
    globalMiddlewareConfigFnTmplData =
      let maybeGlobalMiddlewareConfigFn = (getApp spec).server >>= AS.App.Server.middlewareConfigFn
          globalMiddlewareConfigFnAlias = "_waspGlobalMiddlewareConfigFn"
          maybeGlobalMiddlewareConfigFnImports = getAliasedJsImportStmtAndIdentifier globalMiddlewareConfigFnAlias [reldirP|../|] <$> maybeGlobalMiddlewareConfigFn
       in object
            [ "isDefined" .= isJust maybeGlobalMiddlewareConfigFnImports,
              "importStatement" .= maybe "" fst maybeGlobalMiddlewareConfigFnImports,
              "importAlias" .= globalMiddlewareConfigFnAlias
            ]

genOperationsMiddleware :: AppSpec -> Generator FileDraft
genOperationsMiddleware spec =
  return $
    C.mkTmplFdWithDstAndData
      (C.asTmplFile [relfile|src/middleware/operations.ts|])
      (C.asServerFile [relfile|src/middleware/operations.ts|])
      (Just tmplData)
  where
    tmplData = object ["isAuthEnabled" .= (isAuthEnabled spec :: Bool)]
