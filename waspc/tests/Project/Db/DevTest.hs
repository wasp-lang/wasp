module Project.Db.DevTest where

import Fixtures.AppSpec (basicAppSpec)
import NeatInterpolation (trimming)
import System.Environment (setEnv, unsetEnv)
import Test.Hspec
import Test.Tasty (DependencyType (AllFinish), TestTree, dependentTestGroup)
import Test.Tasty.Hspec (testSpecs)
import qualified Util.Prisma as Util
import qualified Wasp.AppSpec as AS
import Wasp.Project.Db (databaseUrlEnvVarName, directUrlEnvVarName)
import Wasp.Project.Db.Dev (devDatabaseEnvVars, findDevDatabaseUrl)
import qualified Wasp.Project.Db.Dev.Sqlite as DevSqlite

-- | These tests change the process's env vars, so they run one after another
-- (Tasty runs Hspec items in parallel otherwise).
test_findDevDatabaseUrl :: IO TestTree
test_findDevDatabaseUrl =
  dependentTestGroup "findDevDatabaseUrl" AllFinish <$> testSpecs findDevDatabaseUrlSpec

findDevDatabaseUrlSpec :: Spec
findDevDatabaseUrlSpec = do
  it "returns the SQLite dev database when the user hasn't configured a database" $ do
    unsetEnv databaseUrlEnvVarName
    findDevDatabaseUrl sqliteAppSpec
      `shouldReturn` Just DevSqlite.defaultDevDbFile

  it ("returns nothing when the user set " <> databaseUrlEnvVarName <> " in .env.server") $ do
    unsetEnv databaseUrlEnvVarName
    findDevDatabaseUrl sqliteAppSpec {AS.devEnvVarsServer = [(databaseUrlEnvVarName, userDbUrl)]}
      `shouldReturn` Nothing

  it ("returns " <> databaseUrlEnvVarName <> " when the user set it in the environment, but not " <> directUrlEnvVarName) $ do
    setEnv databaseUrlEnvVarName userDbUrl
    unsetEnv directUrlEnvVarName
    result <- findDevDatabaseUrl sqliteAppSpec
    unsetEnv databaseUrlEnvVarName
    result `shouldBe` Just userDbUrl

  it ("returns nothing when the user set both " <> databaseUrlEnvVarName <> " and " <> directUrlEnvVarName <> " in the environment") $ do
    setEnv databaseUrlEnvVarName userDbUrl
    setEnv directUrlEnvVarName userDirectDbUrl
    result <- findDevDatabaseUrl sqliteAppSpec
    unsetEnv databaseUrlEnvVarName
    unsetEnv directUrlEnvVarName
    result `shouldBe` Nothing
  where
    userDbUrl = "postgresql://userUser:userPass@localhost:9999/userDb"
    userDirectDbUrl = "postgresql://userUser:userPass@localhost:9998/userDb"

    sqliteAppSpec = basicAppSpec {AS.prismaSchema = sqlitePrismaSchema}

    sqlitePrismaSchema =
      Util.getPrismaSchema
        [trimming|
          datasource db {
            provider = "sqlite"
            url = env("DATABASE_URL")
          }
        |]

spec_devDatabaseEnvVars :: Spec
spec_devDatabaseEnvVars = do
  describe "devDatabaseEnvVars" $ do
    it "sets nothing when there is no database URL" $
      devDatabaseEnvVars Nothing `shouldBe` []

    it ("sets both " <> databaseUrlEnvVarName <> " and " <> directUrlEnvVarName <> " to the database URL") $
      devDatabaseEnvVars (Just dbUrl)
        `shouldBe` [(databaseUrlEnvVarName, dbUrl), (directUrlEnvVarName, dbUrl)]
  where
    dbUrl = "postgresql://user:pass@localhost:5432/db"
