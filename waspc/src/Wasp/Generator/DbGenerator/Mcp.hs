module Wasp.Generator.DbGenerator.Mcp
  ( injectMcp,
  )
where

import Data.Text qualified as T
import NeatInterpolation (trimming)
import Wasp.AppSpec.App.Mcp
  ( connectionEntityName,
    mcpConnectionsFieldOnAuthEntityName,
  )
import Wasp.AppSpec.Entity qualified as AS.Entity
import Wasp.Generator.DbGenerator.Auth qualified as DbAuth
import Wasp.Generator.DbGenerator.Common (addFieldToEntity, parseEntity)
import Wasp.Generator.Monad (Generator)
import Wasp.Psl.Ast.Model qualified as Psl.Model

injectMcp :: [AS.Entity.Entity] -> Generator [AS.Entity.Entity]
injectMcp entities = do
  connectionEntity <- parseEntity connectionEntityName connectionPslBody
  return $ map addConnectionsRelationToAuth entities ++ [connectionEntity]
  where
    addConnectionsRelationToAuth entity
      | AS.Entity.getName entity == DbAuth.authEntityName = addFieldToEntity connectionsField entity
      | otherwise = entity
    connectionsField =
      Psl.Model.Field
        mcpConnectionsFieldOnAuthEntityName
        (Psl.Model.UserType connectionEntityName)
        [Psl.Model.List]
        []

-- NOTE: `scopes` and `requestedScopes` are stored as JSON arrays because SQLite lacks Prisma scalar lists.
connectionPslBody :: String
connectionPslBody =
  T.unpack
    [trimming|
      id                  String    @id @default(uuid())
      authId              ${authEntityIdTypeText}
      auth                ${authEntityNameText} @relation(fields: [authId], references: [id], onDelete: Cascade)
      clientId            String
      clientName          String
      scopes              String    @default("[]")
      requestedScopes     String    @default("[]")
      refreshGeneration   Int       @default(0)
      createdAt           DateTime  @default(now())
      lastUsedAt          DateTime?
      revokedAt           DateTime?

      @@index([authId, clientId])
    |]
  where
    authEntityIdTypeText = T.pack DbAuth.authEntityIdType
    authEntityNameText = T.pack DbAuth.authEntityName
