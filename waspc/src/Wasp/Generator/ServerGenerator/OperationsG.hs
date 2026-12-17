module Wasp.Generator.ServerGenerator.OperationsG
  ( genOperations,
    queryFileInSrcDir,
    actionFileInSrcDir,
    operationFileInSrcDir,
  )
where

import Data.Aeson (object, (.=))
import Data.Aeson qualified as Aeson
import Data.Maybe (fromJust)
import StrongPath (Dir, File', Path, Path', Posix, Rel, reldir, reldirP, relfile, (</>))
import StrongPath qualified as SP
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.Action qualified as AS.Action
import Wasp.AppSpec.Operation qualified as AS.Operation
import Wasp.AppSpec.Query qualified as AS.Query
import Wasp.Generator.Common (makeJsonWithEntityData)
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.ServerGenerator.Common qualified as C
import Wasp.Generator.ServerGenerator.JsImport (extImportToImportJson)
import Wasp.Util ((<++>))

genOperations :: AppSpec -> Generator [FileDraft]
genOperations spec =
  genQueries spec
    <++> genActions spec

genQueries :: AppSpec -> Generator [FileDraft]
genQueries = mapM genQuery . AS.getQueries

genActions :: AppSpec -> Generator [FileDraft]
genActions = mapM genAction . AS.getActions

-- | Here we generate JS file that basically imports JS query function provided by user,
--   decorates it (mostly injects stuff into it) and exports. Idea is that the rest of the server,
--   and user also, should use this new JS function, and not the old one directly.
genQuery :: AS.Query.Query -> Generator FileDraft
genQuery query = return $ C.mkTmplFdWithDstAndData tmplFile dstFile (Just tmplData)
  where
    operation = AS.Operation.QueryOp query
    tmplFile = C.asTmplFile [relfile|src/queries/_query.ts|]
    dstFile = C.serverSrcDirInServerRootDir </> queryFileInSrcDir query.name
    tmplData = operationTmplData operation

-- | Analogous to genQuery.
genAction :: AS.Action.Action -> Generator FileDraft
genAction action = return $ C.mkTmplFdWithDstAndData tmplFile dstFile (Just tmplData)
  where
    operation = AS.Operation.ActionOp action
    tmplFile = [relfile|src/actions/_action.ts|]
    dstFile = C.serverSrcDirInServerRootDir </> actionFileInSrcDir action.name
    tmplData = operationTmplData operation

queryFileInSrcDir :: String -> Path' (Rel C.ServerSrcDir) File'
queryFileInSrcDir queryName =
  [reldir|queries|]
    -- TODO: fromJust here could fail if there is some problem with the name, we should handle this.
    </> fromJust (SP.parseRelFile $ queryName ++ ".ts")

actionFileInSrcDir :: String -> Path' (Rel C.ServerSrcDir) File'
actionFileInSrcDir actionName =
  [reldir|actions|]
    -- TODO: fromJust here could fail if there is some problem with the name, we should handle this.
    </> fromJust (SP.parseRelFile $ actionName ++ ".ts")

operationFileInSrcDir :: AS.Operation.Operation -> Path' (Rel C.ServerSrcDir) File'
operationFileInSrcDir (AS.Operation.QueryOp query) = queryFileInSrcDir query.name
operationFileInSrcDir (AS.Operation.ActionOp action) = actionFileInSrcDir action.name

operationTmplData :: AS.Operation.Operation -> Aeson.Value
operationTmplData operation =
  object
    [ "jsFn" .= extImportToImportJson relPathFromOperationsDirToServerSrcDir (Just $ AS.Operation.getFn operation),
      "entities"
        .= maybe
          []
          (map (makeJsonWithEntityData . AS.refName))
          (AS.Operation.getEntities operation)
    ]
  where
    relPathFromOperationsDirToServerSrcDir :: Path Posix (Rel importLocation) (Dir C.ServerSrcDir)
    relPathFromOperationsDirToServerSrcDir = [reldirP|../|]
