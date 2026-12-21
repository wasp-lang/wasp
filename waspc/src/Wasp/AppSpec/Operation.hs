module Wasp.AppSpec.Operation
  ( Operation (..),
    getName,
    getFn,
    getEntities,
    getAuth,
    getExpose,
    getMcpTool,
    getMcpToolName,
    isExposedToClient,
    isQuery,
  )
where

import Wasp.AppSpec.Action (Action)
import Wasp.AppSpec.Action qualified as Action
import Wasp.AppSpec.Core.Ref (Ref)
import Wasp.AppSpec.Entity (Entity)
import Wasp.AppSpec.Expose (Expose)
import Wasp.AppSpec.Expose qualified as Expose
import Wasp.AppSpec.Expose.McpTool (McpTool)
import Wasp.AppSpec.Expose.McpTool qualified as McpTool
import Wasp.AppSpec.ExtImport (ExtImport)
import Wasp.AppSpec.Query (Query)
import Wasp.AppSpec.Query qualified as Query

-- | Common "interface" for queries and actions.
data Operation
  = QueryOp Query
  | ActionOp Action
  deriving (Show)

getName :: Operation -> String
getName (QueryOp query) = query.name
getName (ActionOp action) = action.name

getFn :: Operation -> ExtImport
getFn (QueryOp query) = query.fn
getFn (ActionOp action) = action.fn

getEntities :: Operation -> Maybe [Ref Entity]
getEntities (QueryOp query) = query.entities
getEntities (ActionOp action) = action.entities

getAuth :: Operation -> Maybe Bool
getAuth (QueryOp query) = query.auth
getAuth (ActionOp action) = action.auth

getExpose :: Operation -> Maybe Expose
getExpose (QueryOp query) = query.expose
getExpose (ActionOp action) = action.expose

isQuery :: Operation -> Bool
isQuery (QueryOp _) = True
isQuery (ActionOp _) = False

getMcpTool :: Operation -> Maybe McpTool
getMcpTool = Expose.getMcpTool . getExpose

isExposedToClient :: Operation -> Bool
isExposedToClient = Expose.isExposedToClient . getExpose

getMcpToolName :: Operation -> McpTool -> String
getMcpToolName operation = McpTool.getName (getName operation)
