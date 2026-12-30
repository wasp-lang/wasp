module AppSpec.Valid.McpTest where

import Data.List (isInfixOf)
import Data.Maybe (fromJust)
import Data.Text qualified as T
import Fixtures.AppSpec (basicApp, basicAppSpec)
import StrongPath qualified as SP
import Test.Hspec
import Util.Prisma qualified as Util
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.Action qualified as AS.Action
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App.Auth qualified as AS.Auth
import Wasp.AppSpec.App.Mcp qualified as AS.Mcp
import Wasp.AppSpec.Core.Decl qualified as AS.Decl
import Wasp.AppSpec.Core.Ref qualified as AS.Core.Ref
import Wasp.AppSpec.Entity qualified as AS.Entity
import Wasp.AppSpec.Expose qualified as AS.Expose
import Wasp.AppSpec.Expose.McpTool qualified as AS.McpTool
import Wasp.AppSpec.ExtImport qualified as AS.ExtImport
import Wasp.AppSpec.Page qualified as AS.Page
import Wasp.AppSpec.Query qualified as AS.Query
import Wasp.AppSpec.Route qualified as AS.Route
import Wasp.AppSpec.Valid qualified as ASV
import Wasp.Util.TextStyle (stripStyles)
import Wasp.Valid qualified as Valid

spec_McpValidation :: Spec
spec_McpValidation = do
  it "accepts a valid MCP setup" $ do
    validate defaultSetup `shouldBe` []

  it "accepts operations without expose.mcp when app.mcp is off" $ do
    validate defaultSetup {setupMcp = Nothing, setupTools = []} `shouldBe` []

  it "requires app.mcp for expose.mcp" $ do
    validate defaultSetup {setupMcp = Nothing}
      `shouldHaveErrorContaining` "The query \"getTasks\" sets expose.mcp, which requires app.mcp."

  it "requires auth for app.mcp" $ do
    validate defaultSetup {setupAuth = False}
      `shouldHaveErrorContaining` "app.mcp requires app.auth"

  it "refuses expose.mcp on an operation with auth: false" $ do
    validate defaultSetup {setupQueryAuth = Just False}
      `shouldHaveErrorContaining` "has `auth: false`"

  it "requires the consent page to need auth" $ do
    validate defaultSetup {setupConsentAuthRequired = Nothing}
      `shouldHaveErrorContaining` "must point to a page with `authRequired: true`"

  it "requires non-empty instructions and descriptions" $ do
    validate defaultSetup {setupInstructions = "  "}
      `shouldHaveErrorContaining` "app.mcp.instructions can't be empty"
    validate defaultSetup {setupTools = [tool {AS.McpTool.description = ""}]}
      `shouldHaveErrorContaining` "needs a description"

  it "checks tool names" $ do
    validate defaultSetup {setupTools = [tool {AS.McpTool.name = Just "ListTasks"}]}
      `shouldHaveErrorContaining` "The MCP tool name \"ListTasks\""
    validate defaultSetup {setupTools = [tool {AS.McpTool.name = Just ""}]}
      `shouldHaveErrorContaining` "The MCP tool name (The query \"getTasks\") can't be empty."
    validate defaultSetup {setupTools = [tool {AS.McpTool.name = Just "  "}]}
      `shouldHaveErrorContaining` "The MCP tool name (The query \"getTasks\") can't be empty."
    validate defaultSetup {setupTools = [tool {AS.McpTool.name = Just (replicate 65 'a')}]}
      `shouldHaveErrorContaining` "at most 64 characters long"
    validate defaultSetup {setupTools = [tool {AS.McpTool.name = Just "list_tasks"}, tool {AS.McpTool.name = Just "list_tasks"}]}
      `shouldHaveErrorContaining` "More than one operation is exposed as the MCP tool \"list_tasks\""
    validate defaultSetup {setupTools = [tool {AS.McpTool.name = Just "whoami"}]}
      `shouldHaveErrorContaining` "taken by the built-in tool"
    validate defaultSetup {setupTools = [tool {AS.McpTool.name = Just "whoami"}], setupWhoamiTool = Just False}
      `shouldBe` []

  it "names tools after their operation by default" $ do
    validate defaultSetup {setupTools = [tool, tool]} `shouldBe` []
    validate defaultSetup {setupTools = [tool, tool {AS.McpTool.name = Just "get_tasks"}]}
      `shouldHaveErrorContaining` "More than one operation is exposed as the MCP tool \"get_tasks\""

  it "refuses destructive on a query, since queries are read-only" $ do
    validate defaultSetup {setupTools = [tool {AS.McpTool.destructive = Just (AS.McpTool.McpDestructive Nothing)}]}
      `shouldHaveErrorContaining` "The query \"getTasks\" sets expose.mcp.destructive, but queries are read-only."

  it "accepts declared scopes and tools that use them" $ do
    validate defaultSetup {setupScopes = Just validScopes, setupTools = [tool {AS.McpTool.scope = Just "tasks:read"}]}
      `shouldBe` []

  it "requires a tool's scope to be declared" $ do
    validate defaultSetup {setupTools = [tool {AS.McpTool.scope = Just "tasks:read"}]}
      `shouldHaveErrorContaining` "needs the scope \"tasks:read\", which isn't declared in app.mcp.scopes."

  it "checks scope names, labels and implies" $ do
    let withScopes scopes = validate defaultSetup {setupScopes = Just scopes}
    withScopes [scope "tasks read" "View"]
      `shouldHaveErrorContaining` "The MCP scope name \"tasks read\" (app.mcp.scopes) must be printable ASCII without spaces, quotes, or backslashes."
    withScopes [scope "" "View"]
      `shouldHaveErrorContaining` "An MCP scope name (app.mcp.scopes) can't be empty."
    withScopes [scope "  " "View"]
      `shouldHaveErrorContaining` "An MCP scope name (app.mcp.scopes) can't be empty."
    withScopes [scope "tasks:read" "View", scope "tasks:read" "Read"]
      `shouldHaveErrorContaining` "The MCP scope \"tasks:read\" is declared more than once"
    withScopes [scope "tasks:read" " "]
      `shouldHaveErrorContaining` "The MCP scope \"tasks:read\" needs a label"
    withScopes [(scope "tasks:write" "Edit") {AS.Mcp.implies = Just ["tasks:read"]}]
      `shouldHaveErrorContaining` "implies the scope \"tasks:read\", which isn't declared"
    withScopes [(scope "tasks:write" "Edit") {AS.Mcp.implies = Just [""]}]
      `shouldHaveErrorContaining` "implies a scope with an empty name, which isn't declared"
    withScopes
      [ (scope "a" "A") {AS.Mcp.implies = Just ["b"]},
        (scope "b" "B") {AS.Mcp.implies = Just ["a"]}
      ]
      `shouldHaveErrorContaining` "The MCP scope \"a\" implies itself"

  it "requires confirmRoute for destructive tools, once however many there are" $ do
    let errors = validate defaultSetup {setupActionTools = [tool {AS.McpTool.destructive = Just (AS.McpTool.McpDestructive Nothing)}, tool {AS.McpTool.destructive = Just (AS.McpTool.McpDestructive Nothing)}]}
    [() | Valid.GenericValidationError message <- errors, "set app.mcp.confirmRoute" `isInfixOf` stripStyles message] `shouldSatisfy` ((== 1) . length)

  it "accepts a destructive tool with a confirm route" $ do
    validate defaultSetup {setupActionTools = [tool {AS.McpTool.destructive = Just (AS.McpTool.McpDestructive Nothing)}], setupConfirm = True}
      `shouldBe` []

  it "requires the confirm page to need auth" $ do
    validate defaultSetup {setupActionTools = [tool {AS.McpTool.destructive = Just (AS.McpTool.McpDestructive Nothing)}], setupConfirm = True, setupConfirmAuthRequired = Nothing}
      `shouldHaveErrorContaining` "(app.mcp.confirmRoute) must point to a page with `authRequired: true`"

  it "says only that a name is empty, when a scope or a tool has none" $ do
    let withScopes scopes = validate defaultSetup {setupScopes = Just scopes}
    map describeError (withScopes [scope "" "", scope "" ""])
      `shouldBe` ["An MCP scope name (app.mcp.scopes) can't be empty. It must be printable ASCII without spaces, quotes, or backslashes.", "An MCP scope name (app.mcp.scopes) can't be empty. It must be printable ASCII without spaces, quotes, or backslashes."]
    map describeError (validate defaultSetup {setupTools = [tool {AS.McpTool.name = Just "", AS.McpTool.description = ""}]})
      `shouldBe` ["The MCP tool name (The query \"getTasks\") can't be empty. It must start with a lowercase letter, contain only lowercase letters, digits, or underscores, and be at most 64 characters long (e.g. \"list_tasks\")."]

  it "says in words that a tool needs a scope with an empty name" $ do
    validate defaultSetup {setupTools = [tool {AS.McpTool.scope = Just ""}]}
      `shouldHaveErrorContaining` "needs a scope with an empty name, which isn't declared in app.mcp.scopes."

  it "checks initialScopes against the declared scopes" $ do
    let withInitial initial = validate defaultSetup {setupScopes = Just validScopes, setupMcpOverrides = \mcp -> mcp {AS.Mcp.initialScopes = Just initial}}
    withInitial ["tasks:read"] `shouldBe` []
    withInitial [] `shouldHaveErrorContaining` "app.mcp.initialScopes can't be empty"
    withInitial ["tasks:delete"] `shouldHaveErrorContaining` "app.mcp.initialScopes has the scope \"tasks:delete\", which isn't declared"
    withInitial [""] `shouldHaveErrorContaining` "app.mcp.initialScopes has a scope with an empty name, which isn't declared"

  it "checks the rate limit" $ do
    validate defaultSetup {setupMcpOverrides = \mcp -> mcp {AS.Mcp.rateLimit = Just (AS.Mcp.RateLimitEnabled (Just 0) (Just 60))}}
      `shouldHaveErrorContaining` "app.mcp.rateLimit.maxRequests must be a positive whole number."

  it "reserves the names of the entities Wasp adds" $ do
    validate defaultSetup {setupExtraModels = "model McpConnection {\n  id String @id\n}"}
      `shouldHaveErrorContaining` "The entity name \"McpConnection\" is reserved"

  it "refuses a consent route with parameters" $ do
    validate defaultSetup {setupConsentPath = "/connect/:client"}
      `shouldHaveErrorContaining` "(app.mcp.consentRoute) can't have parameters in its path"
  where
    tool =
      AS.McpTool.McpTool
        { AS.McpTool.name = Nothing,
          AS.McpTool.title = Nothing,
          AS.McpTool.scope = Nothing,
          AS.McpTool.insufficientScope = Nothing,
          AS.McpTool.description = "Lists the user's tasks.",
          AS.McpTool.input = dummyExtImport,
          AS.McpTool.output = Nothing,
          AS.McpTool.idempotent = Nothing,
          AS.McpTool.openWorld = Nothing,
          AS.McpTool.destructive = Nothing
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
          setupScopes = Nothing,
          setupActionTools = [],
          setupConfirm = False,
          setupConfirmAuthRequired = Just True,
          setupMcpOverrides = id,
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
    setupScopes :: Maybe [AS.Mcp.McpScope],
    setupActionTools :: [AS.McpTool.McpTool],
    setupConfirm :: Bool,
    setupConfirmAuthRequired :: Maybe Bool,
    setupMcpOverrides :: AS.Mcp.Mcp -> AS.Mcp.Mcp,
    setupExtraModels :: String
  }

scope :: String -> String -> AS.Mcp.McpScope
scope name label = AS.Mcp.McpScope {AS.Mcp.name = name, AS.Mcp.label = label, AS.Mcp.description = Nothing, AS.Mcp.implies = Nothing}

validScopes :: [AS.Mcp.McpScope]
validScopes =
  [ scope "tasks:read" "View your tasks",
    (scope "tasks:write" "Edit your tasks") {AS.Mcp.implies = Just ["tasks:read"]}
  ]

validate :: Setup -> [Valid.ValidationError]
validate setup = ASV.validateAppSpec (makeSpec setup)

describeError :: Valid.ValidationError -> String
describeError (Valid.GenericValidationError message) = stripStyles message
describeError (Valid.GenericValidationWarning message) = stripStyles message

shouldHaveErrorContaining :: [Valid.ValidationError] -> String -> Expectation
shouldHaveErrorContaining errors text =
  errors `shouldSatisfy` any containsText
  where
    containsText (Valid.GenericValidationError message) = text `isInfixOf` stripStyles message
    containsText (Valid.GenericValidationWarning _) = False

makeSpec :: Setup -> AS.AppSpec
makeSpec setup =
  basicAppSpec
    { AS.decls =
        [AS.Decl.makeDecl app, consentPageDecl, consentRouteDecl, homePageDecl, homeRouteDecl]
          ++ (if setupConfirm setup then [confirmPageDecl, confirmRouteDecl] else [])
          ++ zipWith queryDecl [1 :: Int ..] (setupTools setup)
          ++ zipWith actionDecl [1 :: Int ..] (setupActionTools setup)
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
            setupMcpOverrides
              setup
              ( AS.Mcp.Mcp
                  { AS.Mcp.instructions = setupInstructions setup,
                    AS.Mcp.consentRoute = AS.Core.Ref.Ref "McpConsentRoute",
                    AS.Mcp.confirmRoute = if setupConfirm setup then Just (AS.Core.Ref.Ref "McpConfirmRoute") else Nothing,
                    AS.Mcp.whoamiTool = setupWhoamiTool setup,
                    AS.Mcp.scopes = setupScopes setup,
                    AS.Mcp.initialScopes = Nothing,
                    AS.Mcp.insufficientScope = Nothing,
                    AS.Mcp.rateLimit = Nothing
                  }
              )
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
    confirmPageDecl =
      AS.Decl.makeDecl
        AS.Page.Page {AS.Page.name = "McpConfirmPage", AS.Page.component = dummyExtImport, AS.Page.authRequired = setupConfirmAuthRequired setup}
    confirmRouteDecl =
      AS.Decl.makeDecl
        AS.Route.Route {AS.Route.name = "McpConfirmRoute", AS.Route.to = AS.Core.Ref.Ref "McpConfirmPage", AS.Route.path = "/confirm", AS.Route.lazy = Nothing, AS.Route.prerender = []}
    actionDecl index mcpTool =
      AS.Decl.makeDecl
        AS.Action.Action
          { AS.Action.name = "deleteTask" ++ (if index == 1 then "" else show index),
            AS.Action.fn = dummyExtImport,
            AS.Action.entities = Nothing,
            AS.Action.auth = Nothing,
            AS.Action.expose = Just AS.Expose.Expose {AS.Expose.client = Nothing, AS.Expose.mcp = Just mcpTool}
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
