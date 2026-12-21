module Generator.ServerGeneratorTest where

import Data.Text qualified as T
import Fixtures.AppSpec (basicAppSpec)
import Test.Hspec
import Wasp.AppSpec qualified as AS
import Wasp.Generator.FileDraft (FileDraft (FileDraftTextFd))
import Wasp.Generator.FileDraft.TextFileDraft (TextFileDraft (content))
import Wasp.Generator.Monad (runGenerator)
import Wasp.Generator.ServerGenerator (genDevEnv)
import Wasp.Project.BuildType qualified as BuildType

spec_genDevEnv :: Spec
spec_genDevEnv = do
  describe "genDevEnv" $ do
    it "writes the user-provided server env vars" $ do
      genDevEnvContent basicAppSpec {AS.devEnvVarsServer = [("FOO", "bar"), ("BAZ", "qux")]}
        `shouldBe` Just "FOO=bar\nBAZ=qux"

    it "writes an empty file when there are no user-provided server env vars" $ do
      genDevEnvContent basicAppSpec {AS.devEnvVarsServer = []}
        `shouldBe` Just ""

    it "generates no file for production builds" $ do
      case runGenerator $ genDevEnv basicAppSpec {AS.buildType = BuildType.Production} of
        (_, Right drafts) -> length drafts `shouldBe` 0
        (_, Left _) -> expectationFailure "genDevEnv failed"
  where
    genDevEnvContent :: AS.AppSpec -> Maybe T.Text
    genDevEnvContent spec = case runGenerator $ genDevEnv spec of
      (_, Right (FileDraftTextFd draft : _)) -> Just draft.content
      _ -> Nothing
