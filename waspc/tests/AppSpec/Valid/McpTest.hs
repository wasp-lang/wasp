module AppSpec.Valid.McpTest where

import Data.List (isInfixOf)
import Data.Maybe (fromJust)
import qualified Data.Text as T
import Fixtures.AppSpec (basicApp, basicAppSpec)
import qualified StrongPath as SP
import Test.Hspec
import qualified Util.Prisma as Util
import qualified Wasp.AppSpec as AS
import qualified Wasp.AppSpec.App as AS.App
import qualified Wasp.AppSpec.App.Auth as AS.Auth
import qualified Wasp.AppSpec.App.Mcp as AS.Mcp
import qualified Wasp.AppSpec.Core.Decl as AS.Decl
import qualified Wasp.AppSpec.Core.Ref as AS.Core.Ref
import qualified Wasp.AppSpec.Entity as AS.Entity
import qualified Wasp.AppSpec.Expose as AS.Expose
import qualified Wasp.AppSpec.Expose.McpTool as AS.McpTool
import qualified Wasp.AppSpec.ExtImport as AS.ExtImport
import qualified Wasp.AppSpec.Page as AS.Page
import qualified Wasp.AppSpec.Query as AS.Query
import qualified Wasp.AppSpec.Route as AS.Route
import qualified Wasp.AppSpec.Valid as ASV
import qualified Wasp.Valid as Valid

spec_McpValidation :: Spec
spec_McpValidation = do
  it "accepts a valid MCP setup" $ do
    validate defaultSetup `shouldBe` []

  it "accepts operations without expose.mcp when app.mcp is off" $ do
    validate defaultSetup {setupMcp = Nothing, setupTools = []} `shouldBe` []

  it "requires app.mcp for expose.mcp" $ do
    validate defaultSetup {setupMcp = Nothing}
      `shouldHaveErrorContaining` "The query 'getTasks' sets expose.mcp, which requires app.mcp."

  it "requires auth for app.mcp" $ do
    validate defaultSetup {setupAuth = False}
      `shouldHaveErrorContaining` "app.mcp requires app.auth"

  it "refuses expose.mcp on an operation with auth: false" $ do
    validate defaultSetup {setupQueryAuth = Just False}
      `shouldHaveErrorContaining` "has auth: false"

  it "requires the consent page to need auth" $ do
    validate defaultSetup {setupConsentAuthRequired = Nothing}
      `shouldHaveErrorContaining` "must point to a page with authRequired: true"

  it "requires non-empty instructions and descriptions" $ do
    validate defaultSetup {setupInstructions = "  "}
      `shouldHaveErrorContaining` "app.mcp.instructions can't be empty"
    validate defaultSetup {setupTools = [tool {AS.McpTool.description = ""}]}
      `shouldHaveErrorContaining` "needs a description"

  it "checks tool names" $ do
    validate defaultSetup {setupTools = [tool {AS.McpTool.name = Just "ListTasks"}]}
      `shouldHaveErrorContaining` "must start with a lowercase letter"
    validate defaultSetup {setupTools = [tool {AS.McpTool.name = Just (replicate 65 'a')}]}
      `shouldHaveErrorContaining` "at most 64 characters long"
    validate defaultSetup {setupTools = [tool {AS.McpTool.name = Just "list_tasks"}, tool {AS.McpTool.name = Just "list_tasks"}]}
      `shouldHaveErrorContaining` "More than one operation is exposed as the MCP tool 'list_tasks'"
    validate defaultSetup {setupTools = [tool {AS.McpTool.name = Just "whoami"}]}
      `shouldHaveErrorContaining` "taken by the built-in tool"
    validate defaultSetup {setupTools = [tool {AS.McpTool.name = Just "whoami"}], setupWhoamiTool = Just False}
      `shouldBe` []

  it "names tools after their operation by default" $ do
    validate defaultSetup {setupTools = [tool, tool]} `shouldBe` []
    validate defaultSetup {setupTools = [tool, tool {AS.McpTool.name = Just "get_tasks"}]}
      `shouldHaveErrorContaining` "More than one operation is exposed as the MCP tool 'get_tasks'"

  it "reserves the names of the entities Wasp adds" $ do
    validate defaultSetup {setupExtraModels = "model McpConnection {\n  id String @id\n}"}
      `shouldHaveErrorContaining` "The entity name 'McpConnection' is reserved"

  it "refuses a consent route with parameters" $ do
    validate defaultSetup {setupConsentPath = "/connect/:client"}
      `shouldHaveErrorContaining` "(app.mcp.consentRoute) can't have parameters in its path"
  where
    tool =
      AS.McpTool.McpTool
        { AS.McpTool.name = Nothing,
          AS.McpTool.title = Nothing,
          AS.McpTool.description = "Lists the user's tasks.",
          AS.McpTool.input = dummyExtImport,
          AS.McpTool.output = Nothing,
          AS.McpTool.idempotent = Nothing,
          AS.McpTool.openWorld = Nothing
        }
    defaultSetup =
      Setup
        { setupMcp = Just (),
          setupAuth = True,
          setupInstructions = "Tasks keeps a to-do list. Start with list_tasks.",
          setupWhoamiTool = Nothing,
          setupConsentAuthRequired = Just True,
          setupConsentPath = "/connect",
          setupTools = [tool],
          setupQueryAuth = Nothing,
          setupExtraModels = ""
        }

data Setup = Setup
  { setupMcp :: Maybe (),
    setupAuth :: Bool,
    setupInstructions :: String,
    setupWhoamiTool :: Maybe Bool,
    setupConsentAuthRequired :: Maybe Bool,
    setupConsentPath :: String,
    setupTools :: [AS.McpTool.McpTool],
    setupQueryAuth :: Maybe Bool,
    setupExtraModels :: String
  }

validate :: Setup -> [Valid.ValidationError]
validate setup = ASV.validateAppSpec (makeSpec setup)

shouldHaveErrorContaining :: [Valid.ValidationError] -> String -> Expectation
shouldHaveErrorContaining errors text =
  errors `shouldSatisfy` any containsText
  where
    containsText (Valid.GenericValidationError message) = text `isInfixOf` message
    containsText (Valid.GenericValidationWarning _) = False

makeSpec :: Setup -> AS.AppSpec
makeSpec setup =
  basicAppSpec
    { AS.decls =
        [AS.Decl.makeDecl app, consentPageDecl, consentRouteDecl, homePageDecl, homeRouteDecl]
          ++ zipWith queryDecl [1 :: Int ..] (setupTools setup)
          ++ entityDecls,
      AS.prismaSchema = schema
    }
  where
    schema =
      Util.getPrismaSchema
        $ T.pack
        $ unlines
          [ "datasource db {",
            "  provider = \"postgresql\"",
            "  url = env(\"DATABASE_URL\")",
            "}",
            "generator client {",
            "  provider = \"prisma-client-js\"",
            "}",
            "model User {",
            "  id Int @id @default(autoincrement())",
            "}",
            setupExtraModels setup
          ]
    entityDecls = AS.Entity.makeEntityDecls schema

    app =
      basicApp
        { AS.App.auth = if setupAuth setup then Just auth else Nothing,
          AS.App.mcp =
            AS.Mcp.Mcp
              { AS.Mcp.instructions = setupInstructions setup,
                AS.Mcp.consentRoute = AS.Core.Ref.Ref "McpConsentRoute",
                AS.Mcp.whoamiTool = setupWhoamiTool setup
              }
              <$ setupMcp setup
        }

    auth =
      AS.Auth.Auth
        { AS.Auth.userEntity = AS.Core.Ref.Ref "User",
          AS.Auth.methods =
            AS.Auth.AuthMethods
              { AS.Auth.usernameAndPassword = Just AS.Auth.UsernameAndPasswordConfig {AS.Auth.userSignupFields = Nothing, AS.Auth.passwordValidationSchema = Nothing},
                AS.Auth.discord = Nothing,
                AS.Auth.slack = Nothing,
                AS.Auth.google = Nothing,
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

    consentPageDecl =
      AS.Decl.makeDecl
        AS.Page.Page
          { AS.Page.name = "McpConsentPage",
            AS.Page.component = dummyExtImport,
            AS.Page.authRequired = setupConsentAuthRequired setup
          }
    consentRouteDecl =
      AS.Decl.makeDecl
        AS.Route.Route
          { AS.Route.name = "McpConsentRoute",
            AS.Route.to = AS.Core.Ref.Ref "McpConsentPage",
            AS.Route.path = setupConsentPath setup,
            AS.Route.lazy = Nothing,
            AS.Route.prerender = []
          }
    homePageDecl =
      AS.Decl.makeDecl
        AS.Page.Page {AS.Page.name = "HomePage", AS.Page.component = dummyExtImport, AS.Page.authRequired = Nothing}
    homeRouteDecl =
      AS.Decl.makeDecl
        AS.Route.Route {AS.Route.name = "HomeRoute", AS.Route.to = AS.Core.Ref.Ref "HomePage", AS.Route.path = "/", AS.Route.lazy = Nothing, AS.Route.prerender = []}

    queryDecl index mcpTool =
      AS.Decl.makeDecl
        AS.Query.Query
          { AS.Query.name = "getTasks" ++ (if index == 1 then "" else show index),
            AS.Query.fn = dummyExtImport,
            AS.Query.entities = Nothing,
            AS.Query.auth = setupQueryAuth setup,
            AS.Query.expose = Just AS.Expose.Expose {AS.Expose.client = Nothing, AS.Expose.mcp = Just mcpTool}
          }

dummyExtImport :: AS.ExtImport.ExtImport
dummyExtImport =
  AS.ExtImport.ExtImport
    (AS.ExtImport.ExtImportModule "Dummy")
    (fromJust $ SP.parseRelFileP "dummy/File")
    Nothing
