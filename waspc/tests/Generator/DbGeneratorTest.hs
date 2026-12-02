module Generator.DbGeneratorTest where

import Control.Exception (ErrorCall (..), throwIO, try)
import Data.Maybe (fromJust)
import Data.Text (Text)
import qualified Data.Text as T
import StrongPath (Abs, Dir, Path', (</>))
import qualified StrongPath as SP
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)
import Wasp.Generator.Common (GeneratedAppDir)
import Wasp.Generator.DbGenerator (isPrismaSchemaFormatted)
import Wasp.Generator.DbGenerator.Common
  ( MigrateArgs (..),
    dbSchemaFileInGeneratedAppDir,
    defaultMigrateArgs,
  )
import Wasp.Generator.DbGenerator.Jobs (asPrismaCliArgs)
import Wasp.Generator.DbGenerator.Operations (formatSchemaAndRecordChecksum, prismaErrorContainsDbNotCreatedError)
import Wasp.Generator.FileDraft (FileDraft (FileDraftTextFd))
import qualified Wasp.Generator.FileDraft.TextFileDraft as TextFD
import Wasp.Generator.WriteFileDrafts (ChangedGeneratedAppPath, synchronizeFileDraftsWithDisk)
import qualified Wasp.Util.IO as IOUtil

spec_Jobs :: Spec
spec_Jobs =
  it "should produce expected args" $ do
    asPrismaCliArgs defaultMigrateArgs `shouldBe` []
    asPrismaCliArgs (MigrateArgs {_migrationName = Nothing, _isCreateOnlyMigration = True})
      `shouldBe` ["--create-only"]
    asPrismaCliArgs (MigrateArgs {_migrationName = Just "something", _isCreateOnlyMigration = False})
      `shouldBe` ["--name", "something"]
    asPrismaCliArgs (MigrateArgs {_migrationName = Just "something else longer", _isCreateOnlyMigration = False})
      `shouldBe` ["--name", "something else longer"]
    asPrismaCliArgs (MigrateArgs {_migrationName = Just "something", _isCreateOnlyMigration = True})
      `shouldBe` ["--create-only", "--name", "something"]

spec_DbConnectionTest :: Spec
spec_DbConnectionTest =
  describe "prismaErrorContainsDbNotCreatedError" $ do
    it "should not match DB server not available error" $ do
      prismaErrorContainsDbNotCreatedError
        (T.pack "Error: P1001\n\nCan't reach database server at `localhost`:`5432`\n\nPlease make sure your database server is running at `localhost`:`5432`.")
        `shouldBe` False
    it "should not match similar error codes" $ do
      prismaErrorContainsDbNotCreatedError
        (T.pack "Error: P10033\n\nMade up error code")
        `shouldBe` False
    it "should match the DB not created error code" $ do
      prismaErrorContainsDbNotCreatedError
        (T.pack "Error: P1003\n\nDatabase `x` does not exist on the database server at `localhost:5432`.")
        `shouldBe` True

spec_isPrismaSchemaFormatted :: Spec
spec_isPrismaSchemaFormatted =
  describe "isPrismaSchemaFormatted" $ do
    it "is false before the schema is formatted for the first time" $
      withGeneratedAppDir $ \generatedAppDir -> do
        _ <- generateSchema generatedAppDir "model A {}"
        isPrismaSchemaFormatted generatedAppDir `shouldReturn` False
    it "is true after formatting, while code generation doesn't rewrite the schema" $
      withGeneratedAppDir $ \generatedAppDir -> do
        _ <- generateSchema generatedAppDir "model A {}"
        formatSchemaAndRecordChecksum (fakeFormat generatedAppDir) generatedAppDir `shouldReturn` Right ()
        isPrismaSchemaFormatted generatedAppDir `shouldReturn` True
        generateSchema generatedAppDir "model A {}" `shouldReturn` []
        isPrismaSchemaFormatted generatedAppDir `shouldReturn` True
    it "is false after code generation rewrites the schema" $
      withGeneratedAppDir $ \generatedAppDir -> do
        _ <- generateSchema generatedAppDir "model A {}"
        formatSchemaAndRecordChecksum (fakeFormat generatedAppDir) generatedAppDir `shouldReturn` Right ()
        _ <- generateSchema generatedAppDir "model B {}"
        isPrismaSchemaFormatted generatedAppDir `shouldReturn` False
    it "stays false when a compile stops before formatting the rewritten schema" $
      withGeneratedAppDir $ \generatedAppDir -> do
        _ <- generateSchema generatedAppDir "model A {}"
        formatSchemaAndRecordChecksum (fakeFormat generatedAppDir) generatedAppDir `shouldReturn` Right ()
        -- This compile stops before formatting.
        _ <- generateSchema generatedAppDir "model B {}"
        -- The next compile doesn't rewrite the schema, as the draft didn't change.
        generateSchema generatedAppDir "model B {}" `shouldReturn` []
        isPrismaSchemaFormatted generatedAppDir `shouldReturn` False
    it "is false after formatting fails" $
      withGeneratedAppDir $ \generatedAppDir -> do
        _ <- generateSchema generatedAppDir "model A {}"
        formatSchemaAndRecordChecksum (fakeFormat generatedAppDir) generatedAppDir `shouldReturn` Right ()
        formatSchemaAndRecordChecksum (return $ Left "Failed") generatedAppDir `shouldReturn` Left "Failed"
        isPrismaSchemaFormatted generatedAppDir `shouldReturn` False
    it "is false after formatting is interrupted" $
      withGeneratedAppDir $ \generatedAppDir -> do
        _ <- generateSchema generatedAppDir "model A {}"
        formatSchemaAndRecordChecksum (fakeFormat generatedAppDir) generatedAppDir `shouldReturn` Right ()
        (try (formatSchemaAndRecordChecksum (throwIO $ ErrorCall "Interrupted") generatedAppDir) :: IO (Either ErrorCall (Either String ())))
          `shouldReturn` Left (ErrorCall "Interrupted")
        isPrismaSchemaFormatted generatedAppDir `shouldReturn` False
  where
    withGeneratedAppDir :: (Path' Abs (Dir GeneratedAppDir) -> IO a) -> IO a
    withGeneratedAppDir action =
      withSystemTempDirectory "wasp-db-generator-test" $ action . fromJust . SP.parseAbsDir

    -- Writes the schema the way code generation does, so only when its draft changed.
    generateSchema :: Path' Abs (Dir GeneratedAppDir) -> Text -> IO [ChangedGeneratedAppPath]
    generateSchema generatedAppDir schemaContent =
      synchronizeFileDraftsWithDisk
        generatedAppDir
        [ FileDraftTextFd $
            TextFD.TextFileDraft
              { TextFD._dstPath = SP.castFile dbSchemaFileInGeneratedAppDir,
                TextFD._content = schemaContent
              }
        ]

    -- Stands in for `prisma format`, which changes the schema like formatting would.
    fakeFormat :: Path' Abs (Dir GeneratedAppDir) -> IO (Either String ())
    fakeFormat generatedAppDir = do
      let schemaFile = generatedAppDir </> dbSchemaFileInGeneratedAppDir
      schemaContent <- IOUtil.readFileStrict schemaFile
      IOUtil.writeFileFromText schemaFile $ schemaContent <> "\n"
      return $ Right ()
