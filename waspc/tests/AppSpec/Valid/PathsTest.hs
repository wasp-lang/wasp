module AppSpec.Valid.PathsTest where

import Data.List (isInfixOf)
import Fixtures.AppSpec (basicApp, basicAppSpec)
import StrongPath qualified as SP
import Test.Hspec
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.Api qualified as AS.Api
import Wasp.AppSpec.Core.Decl qualified as AS.Decl
import Wasp.AppSpec.Core.Ref qualified as AS.Core.Ref
import Wasp.AppSpec.ExtImport qualified as AS.ExtImport
import Wasp.AppSpec.Page qualified as AS.Page
import Wasp.AppSpec.Route qualified as AS.Route
import Wasp.AppSpec.Valid qualified as ASV
import Wasp.Valid (isValidationError)

spec_PathsValidation :: Spec
spec_PathsValidation = do
  describe "Wasp's own paths" $ do
    it "accepts APIs next to them" $ do
      validateApis [(AS.Api.GET, "/api/tasks"), (AS.Api.GET, "/upload"), (AS.Api.GET, "/authors"), (AS.Api.GET, "/api/auth/me")]
        `shouldBe` []

    it "rejects APIs at or under them" $ do
      validateApis [(AS.Api.GET, "/up")] `shouldHaveErrorContaining` "belongs to Wasp: /up"
      validateApis [(AS.Api.POST, "/AUTH/custom/")] `shouldHaveErrorContaining` "belongs to Wasp: /auth"
      validateApis [(AS.Api.GET, "/socket.io/x")] `shouldHaveErrorContaining` "belongs to Wasp: /socket.io"

    it "rejects pages at or under them" $ do
      validateRoutes ["/up"] `shouldHaveErrorContaining` "belongs to Wasp: /up"
      validateRoutes ["/auth/login"] `shouldHaveErrorContaining` "belongs to Wasp: /auth"
      validateRoutes ["/Operations/"] `shouldHaveErrorContaining` "belongs to Wasp: /operations"
      validateRoutes ["/mcp-app/:page"] `shouldHaveErrorContaining` "belongs to Wasp: /mcp-app"

    it "accepts pages next to them" $ do
      validateRoutes ["/api", "/api/docs", "/authors", "/upload", "/login"] `shouldBe` []

  describe "pages hidden by APIs" $ do
    it "rejects an API with the same path as a page" $ do
      "/tasks" `isHiddenBy` (AS.Api.GET, "/tasks")
      "/tasks" `isHiddenBy` (AS.Api.ALL, "/Tasks/")
      "/" `isHiddenBy` (AS.Api.GET, "/")

    it "accepts APIs with methods that pages don't use" $ do
      "/tasks" `isNotHiddenBy` (AS.Api.POST, "/tasks")

    it "compares paths with parameters" $ do
      "/tasks/:id" `isHiddenBy` (AS.Api.GET, "/tasks/:taskId")
      "/tasks/new" `isHiddenBy` (AS.Api.GET, "/tasks/:taskId")
      "/tasks/:id?" `isHiddenBy` (AS.Api.GET, "/tasks")
      "/tasks/:id" `isNotHiddenBy` (AS.Api.GET, "/tasks/export")
      "/tasks/:id" `isNotHiddenBy` (AS.Api.GET, "/tasks")

    it "compares paths with wildcards" $ do
      "/tasks/:id/edit" `isHiddenBy` (AS.Api.ALL, "/*path")
      "/" `isHiddenBy` (AS.Api.ALL, "/{*path}")
      "/" `isNotHiddenBy` (AS.Api.ALL, "/*path")
      "*" `isHiddenBy` (AS.Api.ALL, "/*path")
      "*" `isNotHiddenBy` (AS.Api.GET, "/:slug")
      "/tasks" `isNotHiddenBy` (AS.Api.ALL, "/api/*path")
  where
    pagePath `isHiddenBy` api =
      validatePaths [api] [pagePath] `shouldHaveErrorContaining` "is hidden by the api"
    pagePath `isNotHiddenBy` api =
      validatePaths [api] [pagePath] `shouldBe` []

    validateApis apis = validatePaths apis ["/some-page"]
    validateRoutes = validatePaths []

    validatePaths apis pagePaths = ASV.validateAppSpec $ makeSpec apis pagePaths

    shouldHaveErrorContaining errors expected =
      errors `shouldSatisfy` any (\e -> isValidationError e && expected `isInfixOf` show e)

makeSpec :: [(AS.Api.HttpMethod, String)] -> [String] -> AS.AppSpec
makeSpec apis pagePaths =
  basicAppSpec {AS.decls = AS.Decl.makeDecl basicApp : apiDecls ++ routeDecls}
  where
    apiDecls =
      [ AS.Decl.makeDecl
          AS.Api.Api
            { AS.Api.name,
              AS.Api.fn = dummyExtImport,
              AS.Api.middlewareConfigFn = Nothing,
              AS.Api.entities = Nothing,
              AS.Api.httpRoute,
              AS.Api.auth = Nothing
            }
      | (i, httpRoute) <- zip [1 :: Int ..] apis,
        let name = "api" ++ show i
      ]

    pageName = "PathsTestPage"
    routeDecls =
      AS.Decl.makeDecl
        AS.Page.Page {AS.Page.name = pageName, AS.Page.component = dummyExtImport, AS.Page.authRequired = Nothing}
        : [ AS.Decl.makeDecl
              AS.Route.Route
                { AS.Route.name,
                  AS.Route.path,
                  AS.Route.to = AS.Core.Ref.Ref pageName,
                  AS.Route.lazy = Nothing,
                  AS.Route.prerender = []
                }
          | (i, path) <- zip [1 :: Int ..] pagePaths,
            let name = "Route" ++ show i
          ]

    dummyExtImport =
      AS.ExtImport.ExtImport
        (AS.ExtImport.ExtImportModule "Dummy")
        [SP.relfileP|dummy/File|]
        Nothing
