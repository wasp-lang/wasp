module Wasp.Generator.ServerGenerator.Db.Seed
  ( genDbSeed,
    dbSeedNameEnvVarName,
    getDbSeeds,
  )
where

import Data.Aeson (object, (.=))
import Data.Aeson qualified as Aeson
import StrongPath (Dir, File, Path, Path', Posix, Rel, reldirP, relfile, (</>))
import StrongPath qualified as SP
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App.Db qualified as AS.Db
import Wasp.AppSpec.App.Server qualified as AS.Server
import Wasp.AppSpec.ExtImport (ExtImport)
import Wasp.AppSpec.Valid (getApp)
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.SdkGenerator.Common qualified as SdkC
import Wasp.Generator.ServerGenerator.Common qualified as C
import Wasp.Generator.ServerGenerator.JsImport (extImportToImportJson)
import Wasp.Project.Common (generatedAppDirInWaspProjectDir)

genDbSeed :: AppSpec -> Generator [FileDraft]
genDbSeed spec =
  return $ case dbSeedData (getDbSeeds spec) maybeOnErrorJsFunction of
    Nothing -> []
    Just tmplData ->
      -- Production builds only type-check the seeds.
      C.mkTmplFdWithData (C.srcDirInServerTemplatesDir </> dbSeedScriptInServerTmplSrcDir) (Just tmplData)
        : if AS.isProduction spec then [] else filesToRunSeeds
  where
    filesToRunSeeds =
      [ C.mkTmplFd [relfile|src/dbSeedEntry.ts|],
        C.mkTmplFdWithData
          [relfile|dbSeed.vite.config.ts|]
          ( Just $
              object
                [ "serverRootDir" .= SP.fromRelDir (generatedAppDirInWaspProjectDir </> C.serverRootDirInGeneratedAppDir),
                  "vitePluginConfigPath" .= SP.fromRelFile (generatedAppDirInWaspProjectDir </> SdkC.vitePluginConfigFileInGeneratedAppDir)
                ]
          )
      ]

    maybeOnErrorJsFunction = AS.Server.onError =<< (getApp spec).server

dbSeedScriptInServerTmplSrcDir :: Path' (Rel C.ServerTemplatesSrcDir) (File ())
dbSeedScriptInServerTmplSrcDir = [relfile|dbSeed.ts|]

pathFromDbSeedScriptToServerSrc :: Path Posix (Rel ()) (Dir C.ServerSrcDir)
pathFromDbSeedScriptToServerSrc = [reldirP|./|]

getDbSeeds :: AppSpec -> Maybe [ExtImport]
getDbSeeds spec = AS.Db.seeds =<< (getApp spec).db

dbSeedData :: Maybe [ExtImport] -> Maybe ExtImport -> Maybe Aeson.Value
dbSeedData Nothing _ = Nothing
dbSeedData (Just []) _ = Nothing
dbSeedData (Just seeds) maybeOnErrorJsFunction =
  Just $
    object
      [ "dbSeeds" .= (dbSeedToTemplateData <$> seeds),
        "onErrorFn" .= extImportToImportJson pathFromDbSeedScriptToServerSrc maybeOnErrorJsFunction,
        "dbSeedNameEnvVarName" .= dbSeedNameEnvVarName
      ]
  where
    dbSeedToTemplateData :: ExtImport -> Aeson.Value
    dbSeedToTemplateData extImport =
      extImportToImportJson pathFromDbSeedScriptToServerSrc (Just extImport)

dbSeedNameEnvVarName :: String
dbSeedNameEnvVarName = "WASP_DB_SEED_NAME"
