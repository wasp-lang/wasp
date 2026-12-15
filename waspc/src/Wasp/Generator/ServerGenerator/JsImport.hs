module Wasp.Generator.ServerGenerator.JsImport where

import Data.Aeson qualified as Aeson
import Data.Maybe (fromJust)
import StrongPath (Dir, Path, Posix, Rel, relDirToPosix, (</>))
import Wasp.AppSpec.ExtImport qualified as EI
import Wasp.Generator.JsImport qualified as GJI
import Wasp.Generator.ServerGenerator.Common (ServerSrcDir, serverSrcDirInGeneratedAppDir)
import Wasp.JsImport
  ( JsImport,
    JsImportAlias,
    JsImportIdentifier,
    JsImportStatement,
  )
import Wasp.JsImport qualified as JI
import Wasp.Project.Common (generatedAppDirInWaspProjectDir, srcDirInWaspProjectDir)
import Wasp.Util.StrongPath (invertRelDir)

extImportToImportJson ::
  Path Posix (Rel importLocation) (Dir ServerSrcDir) ->
  Maybe EI.ExtImport ->
  Aeson.Value
extImportToImportJson pathFromImportLocationToSrcDir maybeExtImport = GJI.jsImportToImportJson jsImport
  where
    jsImport = extImportToJsImport pathFromImportLocationToSrcDir <$> maybeExtImport

extImportToAliasedImportJson ::
  JsImportAlias ->
  Path Posix (Rel importLocation) (Dir ServerSrcDir) ->
  Maybe EI.ExtImport ->
  Aeson.Value
extImportToAliasedImportJson importAlias pathFromImportLocationToSrcDir maybeExtImport = GJI.jsImportToImportJson aliasedJsImport
  where
    jsImport = extImportToJsImport pathFromImportLocationToSrcDir <$> maybeExtImport
    aliasedJsImport = JI.applyJsImportAlias (Just importAlias) <$> jsImport

getJsImportStmtAndIdentifier ::
  Path Posix (Rel importLocation) (Dir ServerSrcDir) ->
  EI.ExtImport ->
  (JsImportStatement, JsImportIdentifier)
getJsImportStmtAndIdentifier pathFromImportLocationToExtCodeDir = JI.getJsImportStmtAndIdentifier . extImportToJsImport pathFromImportLocationToExtCodeDir

getAliasedJsImportStmtAndIdentifier ::
  JsImportAlias ->
  Path Posix (Rel importLocation) (Dir ServerSrcDir) ->
  EI.ExtImport ->
  (JsImportStatement, JsImportIdentifier)
getAliasedJsImportStmtAndIdentifier importAlias pathFromImportLocationToExtCodeDir =
  JI.getJsImportStmtAndIdentifier . JI.applyJsImportAlias (Just importAlias) . extImportToJsImport pathFromImportLocationToExtCodeDir

extImportToJsImport ::
  Path Posix (Rel importLocation) (Dir ServerSrcDir) ->
  EI.ExtImport ->
  JsImport
extImportToJsImport = GJI.extImportToJsImport $ fromJust . relDirToPosix $ waspProjectSrcDirFromServerSrcDir
  where
    -- NOTE: We reference the user project in the generated server project.
    -- This gives us proper error messages (user's file names and line numbers).
    -- The only problem is that file paths are relative from the server project,
    -- resulting in something like `../../../src/foo/bar.ts`.
    waspProjectSrcDirFromServerSrcDir = waspProjectDirFromServerSrcDir </> srcDirInWaspProjectDir
    waspProjectDirFromServerSrcDir = invertRelDir (generatedAppDirInWaspProjectDir </> serverSrcDirInGeneratedAppDir)
