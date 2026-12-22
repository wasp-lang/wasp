module Wasp.Generator.ServerGenerator.Db.Seed
  ( genDbSeed,
    dbSeedNameEnvVarName,
    getDbSeeds,
  )
where

import Data.Aeson (object, (.=))
import Data.Aeson qualified as Aeson
import StrongPath (Dir, File, Path, Path', Posix, Rel, reldirP, relfile, (</>))
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App.Db qualified as AS.Db
import Wasp.AppSpec.App.Server qualified as AS.Server
import Wasp.AppSpec.ExtImport (ExtImport)
import Wasp.AppSpec.Valid (getApp)
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.ServerGenerator.Common qualified as C
import Wasp.Generator.ServerGenerator.JsImport (extImportToImportJson)

genDbSeed :: AppSpec -> Generator [FileDraft]
genDbSeed spec =
  return $ case dbSeedData (getDbSeeds spec) maybeOnErrorJsFunction of
    Nothing -> []
    Just tmplData ->
      [ C.mkTmplFdWithData (C.srcDirInServerTemplatesDir </> dbSeedScriptInServerTmplSrcDir) (Just tmplData),
        C.mkTmplFd [relfile|rollup.dbSeed.config.js|]
      ]
  where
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
