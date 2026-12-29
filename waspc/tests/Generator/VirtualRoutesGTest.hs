module Generator.VirtualRoutesGTest where

import Data.Maybe (fromJust)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Fixtures.AppSpec (basicApp, basicAppSpec)
import StrongPath qualified as SP
import System.FilePath qualified as FP
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.Core.Decl qualified as Decl
import Wasp.AppSpec.Core.Ref qualified as Ref
import Wasp.AppSpec.ExtImport qualified as EI
import Wasp.AppSpec.Page qualified as Page
import Wasp.AppSpec.Route qualified as Route
import Wasp.Generator.FileDraft (Writable (write))
import Wasp.Generator.Monad (runGenerator)
import Wasp.Generator.SdkGenerator.Client.VitePlugin.VirtualWaspModules.VirtualRoutesG (genVirtualRoutesTsx)

spec_genVirtualRoutesTsx :: Spec
spec_genVirtualRoutesTsx =
  describe "genVirtualRoutesTsx" $ do
    it "imports a page once when two eager routes use it" $ do
      rendered <- renderRoutes [route "RootRoute" "/" "MainPage" eager, route "SecondRoute" "/second" "MainPage" eager]
      countOf "import { MainPage }" rendered `shouldBe` 1
      countOf "Component: MainPage," rendered `shouldBe` 2

    it "keeps one import per page when eager routes use different pages" $ do
      rendered <- renderRoutes [route "RootRoute" "/" "MainPage" eager, route "OtherRoute" "/other" "OtherPage" eager]
      countOf "import { MainPage }" rendered `shouldBe` 1
      countOf "import { OtherPage }" rendered `shouldBe` 1

    it "still imports a page eagerly when another route to it is lazy" $ do
      rendered <- renderRoutes [route "RootRoute" "/" "MainPage" lazy, route "SecondRoute" "/second" "MainPage" eager]
      countOf "import { MainPage }" rendered `shouldBe` 1
      countOf "await import(" rendered `shouldBe` 1

    it "does not import pages of lazy routes at the top level" $ do
      rendered <- renderRoutes [route "RootRoute" "/" "MainPage" lazy, route "SecondRoute" "/second" "MainPage" lazy]
      countOf "import { MainPage }" rendered `shouldBe` 0
      countOf "await import(" rendered `shouldBe` 2
  where
    eager = Just False
    lazy = Just True
    countOf needle = T.count needle

renderRoutes :: [Route.Route] -> IO T.Text
renderRoutes routes =
  withSystemTempDirectory "wasp-virtual-routes" $ \tmp -> do
    let outDir = fromJust $ SP.parseAbsDir tmp
        draft = case snd $ runGenerator $ genVirtualRoutesTsx (appSpec routes) of
          Right d -> d
          Left errors -> error (show errors)
    write outDir draft
    TIO.readFile (tmp FP.</> "sdk/wasp/client/vite/virtual-files/routes.tsx")

appSpec :: [Route.Route] -> AS.AppSpec
appSpec routes =
  basicAppSpec
    { AS.decls =
        Decl.makeDecl basicApp
          : [Decl.makeDecl (page "MainPage"), Decl.makeDecl (page "OtherPage")]
          ++ map Decl.makeDecl routes
    }

page :: String -> Page.Page
page name =
  Page.Page
    { Page.name = name,
      Page.component =
        EI.ExtImport
          { EI.name = EI.ExtImportField name,
            EI.path = fromJust $ SP.parseRelFileP $ "src/" ++ name ++ ".tsx",
            EI.alias = Nothing
          },
      Page.authRequired = Nothing
    }

route :: String -> String -> String -> Maybe Bool -> Route.Route
route name path pageName lazy' =
  Route.Route
    { Route.name = name,
      Route.path = path,
      Route.to = Ref.Ref pageName,
      Route.lazy = lazy',
      Route.prerender = []
    }
