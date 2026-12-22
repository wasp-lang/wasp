{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Replace case with maybe" #-}

module Wasp.Generator.ServerGenerator
  ( genServer,
    npmDepsForServer,
    npmDepsFromWasp,
    waspLibsUsedByServer,

    -- * Exported for testing only
    genDevEnv,
  )
where

import Data.Aeson (object, (.=))
import Data.Aeson qualified as Aeson
import Data.Char (toLower)
import Data.Containers.ListUtils (nubOrd)
import Data.Maybe (isJust)
import StrongPath
  ( Dir,
    File,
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
import Wasp.AppSpec.Util (hasEntities, isPgBossJobExecutorUsed)
import Wasp.AppSpec.Valid (getApp, getLowestNodeVersionUserAllows, isAuthEnabled, isMcpEnabled)
import Wasp.AppSpec.WaspRoutes qualified as WaspRoutes
import Wasp.Env (envVarsToDotEnvContent)
import Wasp.ExternalConfig.Npm.Dependency qualified as Npm.Dependency
import Wasp.Generator.DbGenerator.Common (dbSchemaFileInGeneratedAppDir)
import Wasp.Generator.DepVersions
  ( dotenvVersionRange,
    expressTypesVersionRange,
    expressVersionRange,
    superjsonVersionRange,
    typescriptVersionRange,
    viteVersionRange,
  )
import Wasp.Generator.FileDraft (FileDraft, createTextFileDraft)
import Wasp.Generator.Monad (Generator)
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
import Wasp.Generator.ServerGenerator.McpG (genMcp)
import Wasp.Generator.ServerGenerator.NitroG (genNitro, npmDepsForNitro)
import Wasp.Generator.ServerGenerator.OperationsG (genOperations)
import Wasp.Generator.ServerGenerator.OperationsRoutesG (genOperationsRoutes)
import Wasp.Generator.ServerGenerator.WebSocketG (depsRequiredByWebSockets, genWebSockets, mkWebSocketFnImport)
import Wasp.Generator.WaspLibs.AvailableLibs qualified as WaspLibs
import Wasp.Generator.WaspLibs.WaspLib (WaspLib)
import Wasp.Generator.WaspLibs.WaspLib qualified as WaspLib
import Wasp.Node.Version qualified as NodeVersion
import Wasp.Project.Common (SrcTsConfigFile, generatedAppDirInWaspProjectDir, waspProjectDirFromGeneratedAppComponentDir)
import Wasp.SemanticVersion qualified as SV
import Wasp.Util ((<++>))
import Wasp.Util.Js (makeJsStringLiteral)

genServer :: AppSpec -> Generator [FileDraft]
genServer spec =
  sequence
    [ return $ C.mkTmplFd [relfile|README.md|],
      genTsConfigJson spec,
      genPackageJson spec,
      genGitignore
    ]
    <++> genNpmrc spec
    <++> genSrcDir spec
    <++> genDevEnv spec
    <++> genStartProduction spec
    <++> genJobs spec
    <++> genApis spec

-- | Don't generate it if we are building for production, since these env vars are
-- to be used only for development.
genDevEnv :: AppSpec -> Generator [FileDraft]
genDevEnv spec
  | AS.isProduction spec = return []
  | otherwise =
      return
        [ createTextFileDraft
            C.devDotEnvInGeneratedAppDir
            (envVarsToDotEnvContent spec.devEnvVarsServer),
          C.mkTmplFdWithData
            [relfile|src/loadDevEnv.ts|]
            (Just $ object ["devDotEnvPath" .= makeJsStringLiteral (SP.fromRelFile $ generatedAppDirInWaspProjectDir </> C.devDotEnvInGeneratedAppDir)])
        ]

genStartProduction :: AppSpec -> Generator [FileDraft]
genStartProduction spec
  | AS.isProduction spec =
      return
        [ C.mkTmplFdWithData
            [relfile|startProduction.mts|]
            ( Just $
                object
                  [ "clientUrlEnvVarName" .= C.clientUrlEnvVarName,
                    "serverUrlEnvVarName" .= C.serverUrlEnvVarName,
                    "shutdownTimeoutSeconds" .= shutdownTimeoutSeconds,
                    -- The server runs DB migrations on start when the app has entities.
                    "runsMigrations" .= hasEntities spec,
                    "dbSchemaFile" .= SP.fromRelFile (generatedAppDirInWaspProjectDir </> dbSchemaFileInGeneratedAppDir)
                  ]
            )
        ]
  | otherwise = return []
  where
    -- Longer than the 20 seconds that running jobs get to finish.
    shutdownTimeoutSeconds :: Int
    shutdownTimeoutSeconds = 25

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
              "nodeVersionRange" .= (">=" <> show NodeVersion.oldestWaspSupportedNodeVersion)
            ]
      )
  where
    serverDeps = npmDepsForServer spec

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
            ++ npmDepsForNitro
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
              ("vite", show viteVersionRange)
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

genSrcDir :: AppSpec -> Generator [FileDraft]
genSrcDir spec =
  sequence
    [ genFileCopy [relfile|app.ts|],
      genFileCopy [relfile|viteEnv.d.ts|],
      genUncaughtErrorsTs spec,
      genServerJs spec
    ]
    <++> genRoutesDir spec
    <++> genNitro spec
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
              "areThereAnyEntitiesDefined" .= hasEntities spec,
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
        [ "operationsPath" .= WaspRoutes.operationsPath,
          "upPath" .= WaspRoutes.upPath,
          "authPath" .= WaspRoutes.authPath,
          "mcpAppPath" .= WaspRoutes.mcpAppPath,
          "isAuthEnabled" .= (isAuthEnabled spec :: Bool),
          "authRoutes" .= authRoutesTmplData,
          "authRoutePaths" .= nubOrd (snd <$> authRoutes),
          "areThereAnyCustomApiRoutes" .= (not . null $ AS.getApis spec),
          "isMcpEnabled" .= isMcpEnabled spec
        ]

    authRoutes = maybe [] WaspRoutes.getAuthRoutes (getApp spec).auth
    authRoutesTmplData =
      [ object ["method" .= map toLower (show method), "path" .= path]
      | (method, path) <- authRoutes
      ]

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
