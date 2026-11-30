module Generator.SdkGenerator.Client.RouterGeneratorTest where

import Test.Hspec (Spec, describe, it, shouldBe)
import qualified Wasp.AppSpec.Core.Ref as AS.Core.Ref
import qualified Wasp.AppSpec.Route as AS.Route
import Wasp.Generator.SdkGenerator.Client.RouterGenerator (getRouteUrlParams)

spec_RouterGeneratorTest :: Spec
spec_RouterGeneratorTest = do
  describe "getRouteUrlParams" $ do
    it "emits one property when a param name appears multiple times" $ do
      getRouteUrlParams (makeRoute "/feed/:name/:name.xml")
        `shouldBe` [("name", False)]

    it "keeps the property required when any occurrence requires it" $ do
      getRouteUrlParams (makeRoute "/feed/:name?/:name.xml")
        `shouldBe` [("name", False)]
  where
    makeRoute path =
      AS.Route.Route
        { AS.Route.name = "FeedRoute",
          AS.Route.to = AS.Core.Ref.Ref "FeedPage",
          AS.Route.path = path,
          AS.Route.lazy = Nothing,
          AS.Route.prerender = []
        }
