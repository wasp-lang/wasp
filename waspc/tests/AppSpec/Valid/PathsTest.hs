module AppSpec.Valid.PathsTest where

import Data.List (isInfixOf)
import Fixtures.AppSpec (basicApp, basicAppSpec)
import StrongPath qualified as SP
import Test.Hspec
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.Api qualified as AS.Api
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App.Auth qualified as AS.Auth
import Wasp.AppSpec.Core.Decl qualified as AS.Decl
import Wasp.AppSpec.Core.Ref qualified as AS.Core.Ref
import Wasp.AppSpec.ExtImport qualified as AS.ExtImport
import Wasp.AppSpec.Page qualified as AS.Page
import Wasp.AppSpec.Route qualified as AS.Route
import Wasp.AppSpec.Valid qualified as ASV
import Wasp.AppSpec.Valid.Paths qualified as ASV.Paths
import Wasp.Valid (ValidationError, isValidationError)

spec_PathsValidation :: Spec
spec_PathsValidation = do
  describe "Wasp's own paths" $ do
    it "accepts APIs next to them" $ do
      validateApis [(AS.Api.GET, "/api/tasks"), (AS.Api.GET, "/upload"), (AS.Api.GET, "/authors"), (AS.Api.GET, "/api/auth/me")]
        `shouldBe` []

    it "rejects APIs at or under them" $ do
      validateApis [(AS.Api.GET, "/up")] `shouldHaveErrorContaining` "belongs to Wasp: /up"
      validateApis [(AS.Api.POST, "/Operations/custom/")] `shouldHaveErrorContaining` "belongs to Wasp: /operations"
      validateApis [(AS.Api.GET, "/socket.io/x")] `shouldHaveErrorContaining` "belongs to Wasp: /socket.io"

    it "rejects pages at or under them" $ do
      validateRoutes ["/up"] `shouldHaveErrorContaining` "belongs to Wasp: /up"
      validateRoutes ["/Operations/"] `shouldHaveErrorContaining` "belongs to Wasp: /operations"
      validateRoutes ["/mcp-app/:page"] `shouldHaveErrorContaining` "belongs to Wasp: /mcp-app"

    it "accepts pages next to them" $ do
      validateRoutes ["/api", "/api/docs", "/authors", "/upload", "/login"] `shouldBe` []

  describe "Wasp's auth routes" $ do
    it "accepts pages and APIs under /auth that Wasp's routes don't hide" $ do
      validateAuthPaths [(AS.Api.GET, "/auth/spotify"), (AS.Api.ALL, "/auth/me"), (AS.Api.GET, "/auth/username/login")] ["/auth/login", "/auth/:page", "/auth/username/login"]
        `shouldBe` []

    it "rejects pages that Wasp's routes hide" $ do
      validateAuthPaths [] ["/AUTH/me/"] `shouldHaveErrorContaining` "is hidden by Wasp's auth route /auth/me"
      validateAuthPaths [] ["/auth/:provider/login"] `shouldBe` []
      validateAuthPaths [] ["/auth/google/callback"] `shouldHaveErrorContaining` "is hidden by Wasp's auth route /auth/google/callback"

    it "rejects APIs that Wasp's routes hide" $ do
      validateAuthPaths [(AS.Api.POST, "/auth/username/signup")] [] `shouldHaveErrorContaining` "is hidden by Wasp's auth route POST /auth/username/signup"
      validateAuthPaths [(AS.Api.HEAD, "/auth/me")] [] `shouldHaveErrorContaining` "is hidden by Wasp's auth route GET /auth/me"

    it "only knows the routes of the auth methods the app uses" $ do
      validateAuthPaths [(AS.Api.POST, "/auth/email/login")] ["/auth/github/login"] `shouldBe` []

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

-- | Runs the checks for Wasp's auth routes, for an app with username and
-- Google auth.
validateAuthPaths :: [(AS.Api.HttpMethod, String)] -> [String] -> [ValidationError]
validateAuthPaths apis pagePaths =
  ASV.Paths.validateApisDontUseWaspAuthRoutes spec app
    ++ ASV.Paths.validatePagesDontUseWaspAuthRoutes spec app
  where
    spec = makeSpec apis pagePaths
    app = basicApp {AS.App.auth = Just auth}
    auth =
      AS.Auth.Auth
        { AS.Auth.userEntity = AS.Core.Ref.Ref "User",
          AS.Auth.methods =
            AS.Auth.AuthMethods
              { AS.Auth.usernameAndPassword = Just AS.Auth.UsernameAndPasswordConfig {AS.Auth.userSignupFields = Nothing, AS.Auth.passwordValidationSchema = Nothing},
                AS.Auth.discord = Nothing,
                AS.Auth.slack = Nothing,
                AS.Auth.google = Just AS.Auth.ExternalAuthConfig {AS.Auth.configFn = Nothing, AS.Auth.userSignupFields = Nothing},
                AS.Auth.gitHub = Nothing,
                AS.Auth.keycloak = Nothing,
                AS.Auth.microsoft = Nothing,
                AS.Auth.email = Nothing
              },
          AS.Auth.onAuthFailedRedirectTo = "/",
          AS.Auth.onAuthSucceededRedirectTo = Nothing,
          AS.Auth.onBeforeSignup = Nothing,
          AS.Auth.onAfterSignup = Nothing,
          AS.Auth.onAfterEmailVerified = Nothing,
          AS.Auth.onBeforeOAuthRedirect = Nothing,
          AS.Auth.onBeforeLogin = Nothing,
          AS.Auth.onAfterLogin = Nothing
        }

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
