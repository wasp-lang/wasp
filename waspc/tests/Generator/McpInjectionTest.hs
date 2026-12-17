module Generator.McpInjectionTest where

import Data.List (find)
import Test.Hspec
import qualified Wasp.AppSpec.Entity as AS.Entity
import Wasp.Generator.DbGenerator.Common (addFieldToEntity, parseEntity)
import Wasp.Generator.DbGenerator.Mcp (injectMcp)
import Wasp.Generator.Monad (runGenerator)
import qualified Wasp.Psl.Ast.Model as Psl.Model
import qualified Wasp.Psl.Ast.WithCtx as Psl.WithCtx

spec_GeneratorMcpInjectionTest :: Spec
spec_GeneratorMcpInjectionTest = do
  describe "injectMcp" $ do
    it "adds McpConnection and attaches mcpConnections to Auth" $ do
      let authEntity =
            AS.Entity.makeEntity
              $ Psl.Model.Model "Auth"
              $ Psl.Model.Body [Psl.WithCtx.empty $ Psl.Model.ElementField $ Psl.Model.Field "id" Psl.Model.String [] []]
      let taskEntity = AS.Entity.makeEntity $ Psl.Model.Model "Task" $ Psl.Model.Body []
      let entities = case snd $ runGenerator $ injectMcp [authEntity, taskEntity] of
            Right injected -> injected
            Left errors -> error (show errors)
      map AS.Entity.getName entities `shouldBe` ["Auth", "Task", "McpConnection", "McpPendingAction"]
      fieldNames (entityNamed "Auth" entities) `shouldBe` ["id", "mcpConnections"]
      fieldNames (entityNamed "McpConnection" entities)
        `shouldBe` [ "id",
                     "authId",
                     "auth",
                     "clientId",
                     "clientName",
                     "scopes",
                     "requestedScopes",
                     "requireConfirmation",
                     "refreshGeneration",
                     "createdAt",
                     "lastUsedAt",
                     "revokedAt",
                     "pendingActions"
                   ]
      Psl.Model._type (fieldNamed "authId" (entityNamed "McpConnection" entities)) `shouldBe` Psl.Model.String

  describe "DbGenerator.Common PSL helpers" $ do
    it "parses an entity body and appends fields" $ do
      let baseEntity = case snd $ runGenerator $ parseEntity "Sample" "id String @id" of
            Right entity -> entity
            Left errors -> error (show errors)
      let extraField = Psl.Model.Field "label" Psl.Model.String [] []
      let updatedEntity = addFieldToEntity extraField baseEntity
      fieldNames updatedEntity `shouldBe` ["id", "label"]
  where
    entityNamed name entities = case find ((== name) . AS.Entity.getName) entities of
      Just entity -> entity
      Nothing -> error ("No entity " ++ name)
    fieldNames = map Psl.Model.name . AS.Entity.getFields
    fieldNamed name entity = case find ((== name) . Psl.Model.name) (AS.Entity.getFields entity) of
      Just field -> field
      Nothing -> error ("No field " ++ name)
