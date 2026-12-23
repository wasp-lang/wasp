{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Replace case with maybe" #-}

module Wasp.Generator.ServerGenerator
  ( genServer,
    operationsRouteInRootRouter,

    -- * Exported for testing only
    genDotEnv,
  )
where

import Data.Aeson (object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Text qualified as Aeson.Text
import Data.Maybe (fromJust, fromMaybe, isJust)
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
import Wasp.AppSpec.Valid (getApp, isAuthEnabled, isMcpEnabled)
import Wasp.Env (envVarsToDotEnvContent)
import Wasp.Generator.Common (ServerRootDir)
import Wasp.Generator.FileDraft (FileDraft, createTextFileDraft)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.NodeCommand qualified as NodeCommand
import Wasp.Generator.ServerGenerator.ApiRoutesG (genApis)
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
import Wasp.Generator.ServerGenerator.WebSocketG (genWebSockets, mkWebSocketFnImport)
import Wasp.Project.Common (SrcTsConfigFile, WaspProjectDir, waspProjectDirFromGeneratedAppComponentDir)
import Wasp.Util ((<++>))

genServer :: AppSpec -> Generator [FileDraft]
genServer spec =
  sequence
    [ genFileCopy [relfile|README.md|],
      genFileCopy [relfile|rollup.config.js|],
      genFileCopy $ C.asTmplFile $ SP.castFile ServerNodeCommands.loadDotEnvFileInServerRootDir,
      genCreateRollupBundle spec,
      genPrepareProduction spec,
      genVirtualUserModulesPlugin spec,
      genTsConfigJson spec,
      genPackageJson spec,
      genGitignore
    ]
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
      (Just $ object ["srcTsConfigPath" .= SP.fromRelFile (srcTsConfigFileFromServerDir spec)])

genCreateRollupBundle :: AppSpec -> Generator FileDraft
genCreateRollupBundle spec =
  return $
    C.mkTmplFdWithData
      [relfile|src/createRollupBundle.js|]
      (Just $ object ["srcTsConfigPath" .= srcTsConfigPosixPath])
  where
    -- A Windows path's backslashes would be escapes in the JS string.
    srcTsConfigPosixPath = SP.fromRelFileP $ fromJust $ SP.relFileToPosix $ srcTsConfigFileFromServerDir spec

srcTsConfigFileFromServerDir :: AppSpec -> Path' (Rel C.ServerRootDir) (File SrcTsConfigFile)
srcTsConfigFileFromServerDir spec = waspProjectDirFromGeneratedAppComponentDir </> spec.srcTsConfigPath

genPackageJson :: AppSpec -> Generator FileDraft
genPackageJson spec =
  return $
    C.mkTmplFdWithDstAndData
      (C.asTmplFile [relfile|package.json|])
      (C.asServerFile [relfile|package.json|])
      ( Just $
          object
            [ "packageName" .= C.serverPackageName,
              "serverBundleCommand" .= serverBundleCommand,
              "devServerStartCommand" .= devServerStartCommand,
              "startProductionScript"
                .= ( (if runsMigrationsOnStart spec then "npm run db-migrate-prod && " else "")
                       ++ "NODE_ENV=production npm run start"
                   )
            ]
      )
  where
    -- npm scripts run from the server dir.
    serverBundleCommand =
      NodeCommand.toShellCommand ServerNodeCommands.typeCheckServer <> " && " <> NodeCommand.toShellCommand ServerNodeCommands.bundleServer
    devServerStartCommand =
      NodeCommand.toShellCommandFrom waspProjectDirFromServerDir ServerNodeCommands.runServer
    waspProjectDirFromServerDir :: Path' (Rel C.ServerRootDir) (Dir WaspProjectDir) =
      waspProjectDirFromGeneratedAppComponentDir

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
