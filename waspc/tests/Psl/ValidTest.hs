module Psl.ValidTest where

import NeatInterpolation (trimming)
import Test.Hspec
import Util.Prisma qualified as Util
import Wasp.Psl.Valid qualified as PslV
import Wasp.Util.TextStyle (styleLiteral, styleUserProvidedValue)
import Wasp.Valid qualified as Valid

spec_PrismaSchemaValid :: Spec
spec_PrismaSchemaValid = do
  describe "validatePrismaSchema" $ do
    describe "datasource validation" $ do
      it "should validate that some datasource exists" $
        let prismaSchema =
              Util.getPrismaSchema
                [trimming|
                  generator client {
                    provider = "prisma-client-js"
                  }
                |]
         in PslV.validatePrismaSchema prismaSchema
              `shouldBe` [Valid.GenericValidationError $ "Prisma schema must have exactly one " ++ styleLiteral "datasource" ++ " defined."]

      it "should validate that only one datasource exists" $
        let prismaSchema =
              Util.getPrismaSchema
                [trimming|
                  datasource db {}
                  datasource db {}
                  generator client {
                    provider = "prisma-client-js"
                  }
                |]
         in PslV.validatePrismaSchema prismaSchema
              `shouldBe` [Valid.GenericValidationError $ "Prisma schema must have exactly one " ++ styleLiteral "datasource" ++ " defined."]

    describe "generators validation" $ do
      it "should validate that there is at least one generator" $
        let prismaSchema =
              Util.getPrismaSchema
                [trimming|
                  datasource db {
                    provider = "postgresql"
                    url      = env("DATABASE_URL")
                  }
                |]
         in PslV.validatePrismaSchema prismaSchema
              `shouldBe` [Valid.GenericValidationError $ "Prisma schema should have at least one " ++ styleLiteral "generator" ++ " defined."]

      it "should validate that there is at least one client generator" $
        let prismaSchema =
              Util.getPrismaSchema
                [trimming|
                  datasource db {
                    provider = "postgresql"
                    url      = env("DATABASE_URL")
                  }
                  generator bla {
                    provider = "bla"
                  }
                |]
         in PslV.validatePrismaSchema prismaSchema
              `shouldBe` [Valid.GenericValidationError $ "Prisma schema should have at least one " ++ styleLiteral "generator" ++ " with the " ++ styleLiteral "provider" ++ " set to " ++ styleUserProvidedValue "prisma-client-js" ++ "."]
      -- No error, missing db system and unsupported db system error cases
      describe "db system validation" $ do
        it "should not return any error when db system is supported" $
          let prismaSchema =
                Util.getPrismaSchema
                  [trimming|
                    datasource db {
                      provider = "postgresql"
                      url      = env("DATABASE_URL")
                    }

                    generator client {
                      provider = "prisma-client-js"
                      previewFeatures = ["postgresqlExtensions"]
                    }
                  |]
           in PslV.validatePrismaSchema prismaSchema `shouldBe` []

        it "should return an error when db system is missing" $
          let prismaSchema =
                Util.getPrismaSchema
                  [trimming|
                    datasource db {
                      url      = env("DATABASE_URL")
                    }

                    generator client {
                      provider = "prisma-client-js"
                    }
                  |]
           in PslV.validatePrismaSchema prismaSchema
                `shouldBe` [Valid.GenericValidationError $ "You need to specify the " ++ styleLiteral "provider" ++ " field in the " ++ styleLiteral "datasource" ++ " block in your Prisma schema."]

        it "should say in words that the db system is empty" $
          let prismaSchema =
                Util.getPrismaSchema
                  [trimming|
                    datasource db {
                      provider = ""
                      url      = env("DATABASE_URL")
                    }

                    generator client {
                      provider = "prisma-client-js"
                    }
                  |]
           in PslV.validatePrismaSchema prismaSchema
                `shouldBe` [Valid.GenericValidationError $ "The database provider in the " ++ styleLiteral "schema.prisma" ++ " file can't be empty. Wasp supports " ++ styleUserProvidedValue "postgresql" ++ " and " ++ styleUserProvidedValue "sqlite" ++ "."]

        it "should return an error when db system is unsupported" $
          let prismaSchema =
                Util.getPrismaSchema
                  [trimming|
                    datasource db {
                      provider = "mongodb"
                      url      = env("DATABASE_URL")
                    }

                    generator client {
                      provider = "prisma-client-js"
                    }
                  |]
           in PslV.validatePrismaSchema prismaSchema
                `shouldBe` [Valid.GenericValidationError $ "Wasp doesn't support the database provider " ++ styleLiteral "\"mongodb\"" ++ " specified in the " ++ styleLiteral "schema.prisma" ++ " file."]
