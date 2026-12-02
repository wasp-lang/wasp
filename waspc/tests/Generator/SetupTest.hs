module Generator.SetupTest where

import Data.List (inits, nub)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Wasp.Generator.Setup

spec_resolveSetupSteps :: Spec
spec_resolveSetupSteps =
  describe "resolveSetupSteps" $ do
    it "prepares the Prisma CLI" $
      resolveSetupSteps [PrismaCliReady] `shouldBe` [InstallNpmDeps, FormatPrismaSchema]
    it "builds the SDK and the Prisma client it imports" $
      resolveSetupSteps [SdkReady] `shouldBe` [InstallNpmDeps, FormatPrismaSchema, GeneratePrismaClient, BuildSdk]
    it "runs shared prerequisites once for multiple goals" $
      resolveSetupSteps [SdkReady, PrismaCliReady] `shouldBe` [InstallNpmDeps, FormatPrismaSchema, GeneratePrismaClient, BuildSdk]
    it "runs every step for all goals" $
      resolveSetupSteps allSetupGoals `shouldBe` allSetupSteps
    it "runs each step after its prerequisites" $
      map (: []) allSetupGoals
        `shouldSatisfy` all (runsEachStepAfterItsPrerequisites . resolveSetupSteps)
  where
    runsEachStepAfterItsPrerequisites steps =
      and
        [ all (`elem` stepsBefore) (prerequisites step)
        | (step, stepsBefore) <- zip steps (inits steps)
        ]

spec_prerequisites :: Spec
spec_prerequisites =
  describe "prerequisites" $ do
    it "have no cycles" $
      allSetupSteps `shouldSatisfy` all (\step -> step `notElem` transitivePrerequisites step)
  where
    -- Expands the prerequisites a bounded number of times, so a cycle fails
    -- the test instead of looping forever.
    transitivePrerequisites step =
      iterate (\steps -> nub $ steps ++ concatMap prerequisites steps) (prerequisites step)
        !! length allSetupSteps

spec_setupContext :: Spec
spec_setupContext =
  describe "SetupContext" $ do
    it "records the steps that ran" $
      let context =
            recordStepOutcome GeneratePrismaClient StepSkipped
              . recordStepOutcome InstallNpmDeps StepRan
              $ initialSetupContext []
       in (didStepRun InstallNpmDeps context, didStepRun GeneratePrismaClient context)
            `shouldBe` (True, False)

spec_isPrismaSchemaFormatNeeded :: Spec
spec_isPrismaSchemaFormatNeeded =
  describe "isPrismaSchemaFormatNeeded" $ do
    it "skips formatting a schema that is unchanged since it was last formatted" $
      isPrismaSchemaFormatNeeded (initialSetupContext []) True `shouldBe` False
    it "formats a schema that changed since it was last formatted" $
      isPrismaSchemaFormatNeeded (initialSetupContext []) False `shouldBe` True
    it "formats the schema again after npm install ran" $
      isPrismaSchemaFormatNeeded (recordStepOutcome InstallNpmDeps StepRan $ initialSetupContext []) True
        `shouldBe` True
