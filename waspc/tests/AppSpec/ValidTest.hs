module AppSpec.ValidTest where

import Data.List (isInfixOf)
import Data.Maybe (fromJust)
import Fixtures.AppSpec (basicAppSpec)
import StrongPath qualified as SP
import Test.Hspec
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.Action qualified as AS.Action
import Wasp.AppSpec.Api qualified as AS.Api
import Wasp.AppSpec.ApiNamespace qualified as AS.ApiNamespace
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App.Auth qualified as AS.Auth
import Wasp.AppSpec.App.Auth.EmailVerification qualified as AS.Auth.EmailVerification
import Wasp.AppSpec.App.Auth.PasswordReset qualified as AS.Auth.PasswordReset
import Wasp.AppSpec.App.Db qualified as AS.Db
import Wasp.AppSpec.App.EmailSender qualified as AS.EmailSender
import Wasp.AppSpec.App.Wasp qualified as AS.Wasp
import Wasp.AppSpec.Core.Decl qualified as AS.Decl
import Wasp.AppSpec.Core.Ref qualified as AS.Core.Ref
import Wasp.AppSpec.Entity qualified as AS.Entity
import Wasp.AppSpec.ExtImport qualified as AS.ExtImport
import Wasp.AppSpec.Job qualified as AS.Job
import Wasp.AppSpec.Page qualified as AS.Page
import Wasp.AppSpec.Query qualified as AS.Query
import Wasp.AppSpec.Route qualified as AS.Route
import Wasp.AppSpec.Valid qualified as ASV
import Wasp.Project.BuildType qualified as BuildType
import Wasp.Psl.Ast.Argument qualified as Psl.Argument
import Wasp.Psl.Ast.Attribute qualified as Psl.Attribute
import Wasp.Psl.Ast.Model qualified as Psl.Model
import Wasp.Psl.Ast.WithCtx qualified as Psl.WithCtx
import Wasp.SemanticVersion qualified as SV
import Wasp.Util.TextStyle (styleLiteral, styleUserProvidedValue)
import Wasp.Valid qualified as Valid
import Wasp.Version qualified as WV

spec_AppSpecValid :: Spec
spec_AppSpecValid = do
  describe "validateAppSpec" $ do
    describe "should validate that AppSpec has exactly 1 'app' declaration." $ do
      it "returns no error if there is exactly 1 'app' declaration." $ do
        ASV.validateAppSpec (basicAppSpec {AS.decls = [basicAppDecl, basicRouteDecl]}) `shouldBe` []
      it "returns an error if there is no 'app' declaration." $ do
        ASV.validateAppSpec (basicAppSpec {AS.decls = []})
          `shouldBe` [ Valid.GenericValidationError
                         ("You are missing an " ++ styleLiteral "app" ++ " declaration in your Wasp app.")
                     ]
      it "returns an error if there are 2 'app' declarations." $ do
        ASV.validateAppSpec
          ( basicAppSpec
              { AS.decls =
                  [ AS.Decl.makeDecl basicApp {AS.App.name = "app1"},
                    AS.Decl.makeDecl basicApp {AS.App.name = "app2"}
                  ]
              }
          )
          `shouldBe` [ Valid.GenericValidationError
                         ("You have more than one " ++ styleLiteral "app" ++ " declaration in your Wasp app. You have 2.")
                     ]

    describe "'waspVersion' validation" $ do
      describe "should validate 'waspVersion' format" $ do
        let basicAppWithVersionRange versionRange =
              basicApp {AS.App.wasp = AS.Wasp.Wasp {AS.Wasp.version = versionRange}}

        let basicAppSpecWithVersionRange versionRange =
              basicAppSpec
                { AS.decls =
                    [ AS.Decl.makeDecl $ basicAppWithVersionRange versionRange,
                      basicRouteDecl
                    ]
                }

        it "returns no error if waspVersion is compatible" $ do
          ASV.validateAppSpec (basicAppSpec {AS.decls = [basicAppDecl, basicRouteDecl]}) `shouldBe` []

        it "returns an error if 'waspVersion' has an incorrect format" $ do
          let invalidWaspVersion = "$0.5;2"

          ASV.validateAppSpec (basicAppSpecWithVersionRange invalidWaspVersion)
            `shouldBe` [ Valid.GenericValidationError $
                           unlines
                             [ "Invalid Wasp version requirement: " ++ styleUserProvidedValue invalidWaspVersion,
                               "Make sure to use a " ++ styleLiteral "npm" ++ "-compatible version range.",
                               "For example: "
                                 ++ styleUserProvidedValue (show $ SV.backwardsCompatibleWith WV.waspVersion)
                                 ++ ", "
                                 ++ styleUserProvidedValue (show $ SV.approximatelyEquivalentTo WV.waspVersion)
                                 ++ " or "
                                 ++ styleUserProvidedValue (show $ SV.eq WV.waspVersion)
                             ]
                       ]

        it "returns an error if 'waspVersion' is not compatible" $ do
          let incompatibleWaspVersion = WV.waspVersion {SV.major = SV.major WV.waspVersion + 1}

          ASV.validateAppSpec (basicAppSpecWithVersionRange $ "^" ++ show incompatibleWaspVersion)
            `shouldBe` [ Valid.GenericValidationError $
                           unlines
                             [ "Your Wasp version does not match the app's requirements.",
                               "You are running Wasp " ++ styleLiteral (show WV.waspVersion) ++ ".",
                               "This app requires Wasp " ++ styleLiteral ("^" ++ show incompatibleWaspVersion) ++ ".",
                               "To install a specific version of Wasp, do:",
                               "  " ++ styleLiteral "npm i -g @wasp/cli@x.y.z",
                               "where " ++ styleLiteral "x.y.z" ++ " is your desired version.",
                               "Wasp versions before " ++ styleLiteral "0.27" ++ " are published under " ++ styleLiteral "@wasp.sh/wasp-cli" ++ " instead.",
                               "Check " ++ styleLiteral "https://github.com/wasp-lang/wasp/releases" ++ " for the list of valid versions."
                             ]
                       ]

    describe "auth-related validation" $ do
      let userEntityName = "User"
      let validUserEntity =
            AS.Entity.makeEntity $
              Psl.Model.Model
                userEntityName
                ( Psl.Model.Body $
                    Psl.WithCtx.empty
                      <$> [ Psl.Model.ElementField $ makeIdField "id" Psl.Model.String
                          ]
                )
      let validAppAuth =
            AS.Auth.Auth
              { AS.Auth.userEntity = AS.Core.Ref.Ref userEntityName,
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

      describe "should validate that when a page has authRequired, app.auth is also set." $ do
        let makeSpec appAuth pageAuthRequired =
              basicAppSpec
                { AS.decls =
                    [ AS.Decl.makeDecl $
                        basicApp {AS.App.auth = appAuth},
                      AS.Decl.makeDecl $
                        basicPage {AS.Page.authRequired = pageAuthRequired},
                      AS.Decl.makeDecl validUserEntity,
                      basicRouteDecl
                    ]
                }

        it "returns no error if there is no page with authRequired and app.auth is not set" $ do
          ASV.validateAppSpec (makeSpec Nothing Nothing) `shouldBe` []
          ASV.validateAppSpec (makeSpec Nothing (Just False)) `shouldBe` []
        it "returns no error if there is a page with authRequired and app.auth is set" $ do
          ASV.validateAppSpec (makeSpec (Just validAppAuth) (Just True)) `shouldBe` []
        it "returns an error if there is a page with authRequired and app.auth is not set" $ do
          ASV.validateAppSpec (makeSpec Nothing (Just True))
            `shouldBe` [ Valid.GenericValidationError
                           ("Expected " ++ styleLiteral "app.auth" ++ " to be defined since there are Pages with " ++ styleLiteral "authRequired" ++ " set to " ++ styleLiteral "true" ++ ".")
                       ]
        it "contains expected fields" $ do
          ASV.doesUserEntityContainField (makeSpec Nothing Nothing) "id" `shouldBe` Nothing
          ASV.doesUserEntityContainField (makeSpec (Just validAppAuth) Nothing) "id" `shouldBe` Just True
          ASV.doesUserEntityContainField (makeSpec (Just validAppAuth) Nothing) "missing" `shouldBe` Just False

      describe "should validate that UsernameAndPassword and Email auth cannot used at the same time" $ do
        let makeSpec authMethods userEntity =
              basicAppSpec
                { AS.decls =
                    [ AS.Decl.makeDecl $
                        basicApp
                          { AS.App.auth =
                              Just
                                AS.Auth.Auth
                                  { AS.Auth.methods = authMethods,
                                    AS.Auth.userEntity = AS.Core.Ref.Ref userEntityName,
                                    AS.Auth.onAuthFailedRedirectTo = "/",
                                    AS.Auth.onAuthSucceededRedirectTo = Nothing,
                                    AS.Auth.onBeforeSignup = Nothing,
                                    AS.Auth.onAfterSignup = Nothing,
                                    AS.Auth.onAfterEmailVerified = Nothing,
                                    AS.Auth.onBeforeOAuthRedirect = Nothing,
                                    AS.Auth.onBeforeLogin = Nothing,
                                    AS.Auth.onAfterLogin = Nothing
                                  },
                            AS.App.emailSender =
                              Just
                                AS.EmailSender.EmailSender
                                  { AS.EmailSender.provider = AS.EmailSender.Mailgun,
                                    AS.EmailSender.defaultFrom = Nothing
                                  }
                          },
                      AS.Decl.makeDecl userEntity,
                      basicPageDecl,
                      basicRouteDecl
                    ]
                }
        let emailAuthConfig =
              AS.Auth.EmailAuthConfig
                { AS.Auth.userSignupFields = Nothing,
                  AS.Auth.passwordValidationSchema = Nothing,
                  AS.Auth.fromField =
                    AS.EmailSender.EmailFromField
                      { AS.EmailSender.email = "dummy@info.com",
                        AS.EmailSender.name = Nothing
                      },
                  AS.Auth.emailVerification =
                    AS.Auth.EmailVerification.EmailVerificationConfig
                      { AS.Auth.EmailVerification.clientRoute = AS.Core.Ref.Ref basicRouteName,
                        AS.Auth.EmailVerification.getEmailContentFn = Nothing
                      },
                  AS.Auth.passwordReset =
                    AS.Auth.PasswordReset.PasswordResetConfig
                      { AS.Auth.PasswordReset.clientRoute = AS.Core.Ref.Ref basicRouteName,
                        AS.Auth.PasswordReset.getEmailContentFn = Nothing
                      }
                }

        it "returns no error if app.auth is not set" $ do
          ASV.validateAppSpec (makeSpec (AS.Auth.AuthMethods {usernameAndPassword = Nothing, slack = Nothing, discord = Nothing, google = Nothing, keycloak = Nothing, gitHub = Nothing, microsoft = Nothing, email = Nothing}) validUserEntity) `shouldBe` []

        it "returns no error if app.auth is set and only one of UsernameAndPassword and Email is used" $ do
          ASV.validateAppSpec
            ( makeSpec
                ( AS.Auth.AuthMethods
                    { usernameAndPassword =
                        Just
                          AS.Auth.UsernameAndPasswordConfig
                            { AS.Auth.userSignupFields = Nothing,
                              AS.Auth.passwordValidationSchema = Nothing
                            },
                      discord = Nothing,
                      slack = Nothing,
                      google = Nothing,
                      keycloak = Nothing,
                      gitHub = Nothing,
                      microsoft = Nothing,
                      email = Nothing
                    }
                )
                validUserEntity
            )
            `shouldBe` []
          ASV.validateAppSpec (makeSpec (AS.Auth.AuthMethods {usernameAndPassword = Nothing, slack = Nothing, discord = Nothing, google = Nothing, keycloak = Nothing, gitHub = Nothing, microsoft = Nothing, email = Just emailAuthConfig}) validUserEntity) `shouldBe` []

        it "returns an error if app.auth is set and both UsernameAndPassword and Email are used" $ do
          ASV.validateAppSpec
            ( makeSpec
                ( AS.Auth.AuthMethods
                    { usernameAndPassword =
                        Just
                          AS.Auth.UsernameAndPasswordConfig
                            { AS.Auth.userSignupFields = Nothing,
                              AS.Auth.passwordValidationSchema = Nothing
                            },
                      slack = Nothing,
                      discord = Nothing,
                      google = Nothing,
                      keycloak = Nothing,
                      gitHub = Nothing,
                      microsoft = Nothing,
                      email = Just emailAuthConfig
                    }
                )
                validUserEntity
            )
            `shouldContain` [Valid.GenericValidationError $ "Expected " ++ styleLiteral "app.auth" ++ " to use either email or username and password authentication, but not both."]

      describe "should validate that when app.auth is using UsernameAndPassword, user entity is of valid shape." $ do
        let makeSpec appAuth userEntity =
              basicAppSpec
                { AS.decls =
                    [ AS.Decl.makeDecl $
                        basicApp {AS.App.auth = appAuth},
                      AS.Decl.makeDecl (userEntity :: AS.Entity.Entity),
                      basicRouteDecl
                    ]
                }
        let invalidUserEntityWithoutIdField =
              AS.Entity.makeEntity $
                Psl.Model.Model
                  userEntityName
                  ( Psl.Model.Body
                      []
                  )
        let invalidUserEntityWithoutDefaultAttr =
              AS.Entity.makeEntity $
                Psl.Model.Model
                  userEntityName
                  ( Psl.Model.Body $
                      Psl.WithCtx.empty
                        <$> [ Psl.Model.ElementField $
                                Psl.Model.Field
                                  { Psl.Model.name = "id",
                                    Psl.Model._type = Psl.Model.String,
                                    Psl.Model.typeModifiers = [],
                                    Psl.Model.attrs =
                                      [ Psl.Attribute.Attribute
                                          { Psl.Attribute.attrName = "id",
                                            Psl.Attribute.attrArgs = []
                                          }
                                      ]
                                  }
                            ]
                  )

        it "returns no error if app.auth is not set, regardless of shape of user entity" $ do
          ASV.validateAppSpec (makeSpec Nothing invalidUserEntityWithoutIdField) `shouldBe` []
          ASV.validateAppSpec (makeSpec Nothing validUserEntity) `shouldBe` []
        it "returns no error if app.auth is set and user entity is of valid shape" $ do
          ASV.validateAppSpec (makeSpec (Just validAppAuth) validUserEntity) `shouldBe` []
        it "returns an error if app.auth is set and user entity without an ID field" $ do
          ASV.validateAppSpec (makeSpec (Just validAppAuth) invalidUserEntityWithoutIdField)
            `shouldBe` [ Valid.GenericValidationError
                           ("Entity " ++ styleUserProvidedValue "User" ++ " (referenced by " ++ styleLiteral "app.auth.userEntity" ++ ") must have an ID field (specified with the " ++ styleLiteral "@id" ++ " attribute)")
                       ]
        it "returns an error if app.auth is set and user entity with an ID field that is missing the default attr" $ do
          ASV.validateAppSpec (makeSpec (Just validAppAuth) invalidUserEntityWithoutDefaultAttr)
            `shouldBe` [ Valid.GenericValidationError
                           ("Entity " ++ styleUserProvidedValue "User" ++ " (referenced by " ++ styleLiteral "app.auth.userEntity" ++ ") must have an ID field (specified with the " ++ styleLiteral "@id" ++ " attribute) with a default value")
                       ]

      describe "should validate email sender setup." $ do
        let emailAuthConfig =
              AS.Auth.EmailAuthConfig
                { AS.Auth.userSignupFields = Nothing,
                  AS.Auth.passwordValidationSchema = Nothing,
                  AS.Auth.fromField =
                    AS.EmailSender.EmailFromField
                      { AS.EmailSender.email = "dummy@info.com",
                        AS.EmailSender.name = Nothing
                      },
                  AS.Auth.emailVerification =
                    AS.Auth.EmailVerification.EmailVerificationConfig
                      { AS.Auth.EmailVerification.clientRoute = AS.Core.Ref.Ref basicRouteName,
                        AS.Auth.EmailVerification.getEmailContentFn = Nothing
                      },
                  AS.Auth.passwordReset =
                    AS.Auth.PasswordReset.PasswordResetConfig
                      { AS.Auth.PasswordReset.clientRoute = AS.Core.Ref.Ref basicRouteName,
                        AS.Auth.PasswordReset.getEmailContentFn = Nothing
                      }
                }

        let makeSpec emailSender isProduction =
              basicAppSpec
                { AS.buildType = if isProduction then BuildType.Production else BuildType.Development,
                  AS.decls =
                    [ AS.Decl.makeDecl $
                        basicApp
                          { AS.App.auth =
                              Just
                                AS.Auth.Auth
                                  { AS.Auth.methods =
                                      AS.Auth.AuthMethods {email = Just emailAuthConfig, usernameAndPassword = Nothing, slack = Nothing, discord = Nothing, google = Nothing, keycloak = Nothing, gitHub = Nothing, microsoft = Nothing},
                                    AS.Auth.userEntity = AS.Core.Ref.Ref userEntityName,
                                    AS.Auth.onAuthFailedRedirectTo = "/",
                                    AS.Auth.onAuthSucceededRedirectTo = Nothing,
                                    AS.Auth.onBeforeSignup = Nothing,
                                    AS.Auth.onAfterSignup = Nothing,
                                    AS.Auth.onAfterEmailVerified = Nothing,
                                    AS.Auth.onBeforeOAuthRedirect = Nothing,
                                    AS.Auth.onBeforeLogin = Nothing,
                                    AS.Auth.onAfterLogin = Nothing
                                  },
                            AS.App.emailSender
                          },
                      AS.Decl.makeDecl
                        $ AS.Entity.makeEntity
                        $ Psl.Model.Model
                          userEntityName
                          ( Psl.Model.Body $
                              Psl.WithCtx.empty
                                <$> [ Psl.Model.ElementField $ makeIdField "id" Psl.Model.String
                                    ]
                          ),
                      basicPageDecl,
                      basicRouteDecl
                    ]
                }
        let mailgunEmailSender =
              AS.EmailSender.EmailSender
                { AS.EmailSender.provider = AS.EmailSender.Mailgun,
                  AS.EmailSender.defaultFrom = Nothing
                }

        let dummyEmailSender =
              AS.EmailSender.EmailSender
                { AS.EmailSender.provider = AS.EmailSender.Dummy,
                  AS.EmailSender.defaultFrom = Nothing
                }

        it "returns an error if no email sender is set but email auth is used" $ do
          ASV.validateAppSpec (makeSpec Nothing False) `shouldBe` [Valid.GenericValidationError $ styleLiteral "app.emailSender" ++ " must be specified when using email auth. You can use the " ++ styleUserProvidedValue "Dummy" ++ " email sender for development purposes."]
        it "returns no error if email sender is defined while using email auth" $ do
          ASV.validateAppSpec (makeSpec (Just mailgunEmailSender) False) `shouldBe` []
        it "returns no error if the Dummy email sender is used in development" $ do
          ASV.validateAppSpec (makeSpec (Just dummyEmailSender) False) `shouldBe` []
        it "returns an error if the Dummy email sender is used when building the app" $ do
          ASV.validateAppSpec (makeSpec (Just dummyEmailSender) True)
            `shouldBe` [Valid.GenericValidationError $ styleLiteral "app.emailSender" ++ " must not be set to " ++ styleUserProvidedValue "Dummy" ++ " when building for production."]

    describe "duplicate declarations validation" $ do
      -- Page
      let pageDecl = makeBasicPageDecl "testPage"

      -- Route
      let routeDecl = makeBasicRouteDecl "testRoute" "testPage"

      -- Action
      let actionDecl = makeBasicActionDecl "testAction"

      -- Query
      let queryDecl = makeBasicQueryDecl "testQuery"

      -- Api
      let apiDecl1 = makeBasicApiDecl "testApi" (AS.Api.GET, "/foo/bar")
      -- Using a different route not to trigger duplicate route errors
      let apiDecl2 = makeBasicApiDecl "testApi" (AS.Api.GET, "/different/route")

      -- ApiNamespace
      let apiNamespaceDecl1 = makeBasicApiNamespaceDecl "testApiNamespace" "/foo"
      -- Using a different path not to trigger duplicate route errors
      let apiNamespaceDecl2 = makeBasicApiNamespaceDecl "testApiNamespace" "/different/path"

      -- Entity
      let entityDecl = makeBasicEntityDecl "TestEntity"

      -- Job
      let jobDecl = makeBasicJobDecl "testJob"

      let testDuplicateDecls decls declTypeName expectedErrorMessage = it ("returns an error if there are duplicate " ++ declTypeName ++ " declarations") $ do
            ASV.validateAppSpec (basicAppSpec {AS.decls = decls ++ [basicRouteDecl]})
              `shouldBe` [Valid.GenericValidationError expectedErrorMessage]

      testDuplicateDecls [basicAppDecl, pageDecl, pageDecl] "page" ("There are duplicate " ++ styleLiteral "page" ++ " declarations with name " ++ styleUserProvidedValue "testPage" ++ ".")
      testDuplicateDecls [basicAppDecl, routeDecl, routeDecl] "route" ("There are duplicate " ++ styleLiteral "route" ++ " declarations with name " ++ styleUserProvidedValue "testRoute" ++ ".")
      testDuplicateDecls [basicAppDecl, actionDecl, actionDecl] "action" ("There are duplicate " ++ styleLiteral "action" ++ " declarations with name " ++ styleUserProvidedValue "testAction" ++ ".")
      testDuplicateDecls [basicAppDecl, queryDecl, queryDecl] "query" ("There are duplicate " ++ styleLiteral "query" ++ " declarations with name " ++ styleUserProvidedValue "testQuery" ++ ".")
      testDuplicateDecls [basicAppDecl, apiDecl1, apiDecl2] "api" ("There are duplicate " ++ styleLiteral "api" ++ " declarations with name " ++ styleUserProvidedValue "testApi" ++ ".")
      testDuplicateDecls [basicAppDecl, apiNamespaceDecl1, apiNamespaceDecl2] "apiNamespace" ("There are duplicate " ++ styleLiteral "apiNamespace" ++ " declarations with name " ++ styleUserProvidedValue "testApiNamespace" ++ ".")
      testDuplicateDecls [basicAppDecl, entityDecl, entityDecl] "entity" ("There are duplicate " ++ styleLiteral "entity" ++ " declarations with name " ++ styleUserProvidedValue "TestEntity" ++ ".")
      testDuplicateDecls [basicAppDecl, jobDecl, jobDecl] "job" ("There are duplicate " ++ styleLiteral "job" ++ " declarations with name " ++ styleUserProvidedValue "testJob" ++ ".")

    describe "operation entities uniqueness validation" $ do
      let makeActionDeclWithEntities name entityNames =
            AS.Decl.makeDecl
              AS.Action.Action
                { AS.Action.name,
                  AS.Action.auth = Nothing,
                  AS.Action.entities = Just $ AS.Core.Ref.Ref <$> entityNames,
                  AS.Action.fn = dummyExtImport,
                  AS.Action.expose = Nothing
                }
      let makeQueryDeclWithEntities name entityNames =
            AS.Decl.makeDecl
              AS.Query.Query
                { AS.Query.name,
                  AS.Query.auth = Nothing,
                  AS.Query.entities = Just $ AS.Core.Ref.Ref <$> entityNames,
                  AS.Query.fn = dummyExtImport,
                  AS.Query.expose = Nothing
                }
      let makeSpecWithDecls extraDecls =
            basicAppSpec {AS.decls = [basicAppDecl, basicRouteDecl] ++ extraDecls}

      it "returns no error when an action's entities are all unique" $ do
        ASV.validateAppSpec (makeSpecWithDecls [makeActionDeclWithEntities "myAction" ["Task", "User"]])
          `shouldBe` []
      it "returns no error when an operation has no entities" $ do
        ASV.validateAppSpec (makeSpecWithDecls [makeActionDeclWithEntities "myAction" []])
          `shouldBe` []
      it "returns an error when an action lists the same entity more than once" $ do
        ASV.validateAppSpec (makeSpecWithDecls [makeActionDeclWithEntities "myAction" ["Task", "User", "Task"]])
          `shouldBe` [ Valid.GenericValidationError
                         ("The action " ++ styleUserProvidedValue "myAction" ++ " lists the same entity more than once in its " ++ styleLiteral "entities" ++ " list: " ++ styleUserProvidedValue "Task" ++ ". Please remove the duplicate entity references.")
                     ]
      it "returns an error when a query lists the same entity more than once" $ do
        ASV.validateAppSpec (makeSpecWithDecls [makeQueryDeclWithEntities "myQuery" ["Task", "Task"]])
          `shouldBe` [ Valid.GenericValidationError
                         ("The query " ++ styleUserProvidedValue "myQuery" ++ " lists the same entity more than once in its " ++ styleLiteral "entities" ++ " list: " ++ styleUserProvidedValue "Task" ++ ". Please remove the duplicate entity references.")
                     ]

    describe "should validate that api routes are unique" $ do
      let validateApis routes =
            ASV.validateAppSpec $
              basicAppSpec
                { AS.decls =
                    [basicAppDecl, basicRouteDecl]
                      ++ [makeBasicApiDecl ("api" ++ show index) route | (index, route) <- zip [1 :: Int ..] routes]
                }
      let duplicatesError duplicates =
            [Valid.GenericValidationError $ styleLiteral "api" ++ " routes must be unique. Duplicates: " ++ duplicates]

      it "returns no error when every route is declared once" $ do
        validateApis [(AS.Api.GET, "/foo"), (AS.Api.POST, "/foo"), (AS.Api.GET, "/bar")] `shouldBe` []
      it "names a route once, however many times it is declared" $ do
        validateApis [(AS.Api.GET, "/foo"), (AS.Api.GET, "/foo"), (AS.Api.GET, "/foo")]
          `shouldBe` duplicatesError (styleLiteral "GET" ++ " " ++ styleUserProvidedValue "/foo")
      it "names both routes when one of them takes every method" $ do
        validateApis [(AS.Api.POST, "/bar"), (AS.Api.ALL, "/bar")]
          `shouldBe` duplicatesError (styleLiteral "POST" ++ " " ++ styleUserProvidedValue "/bar" ++ " and " ++ styleLiteral "ALL" ++ " " ++ styleUserProvidedValue "/bar")
      it "separates the groups of duplicates with commas" $ do
        validateApis [(AS.Api.GET, "/foo"), (AS.Api.GET, "/foo"), (AS.Api.POST, "/bar"), (AS.Api.ALL, "/bar")]
          `shouldBe` duplicatesError (styleLiteral "GET" ++ " " ++ styleUserProvidedValue "/foo" ++ ", " ++ styleLiteral "POST" ++ " " ++ styleUserProvidedValue "/bar" ++ " and " ++ styleLiteral "ALL" ++ " " ++ styleUserProvidedValue "/bar")
      it "shows a path that is empty" $ do
        validateApis [(AS.Api.GET, ""), (AS.Api.GET, "")]
          `shouldBe` duplicatesError (styleLiteral "GET" ++ " " ++ styleUserProvidedValue "")

    describe "should validate that there's at least one 'route' declaration" $ do
      it "returns no error if there is at least one 'route' declaration" $ do
        ASV.validateAppSpec (basicAppSpec {AS.decls = [basicAppDecl, basicRouteDecl]}) `shouldBe` []
      it "returns an error if there are no 'route' declarations" $ do
        ASV.validateAppSpec (basicAppSpec {AS.decls = [basicAppDecl]})
          `shouldBe` [ Valid.GenericValidationError
                         ("You must have at least one route in your app. You can add it using the " ++ styleLiteral "route" ++ " declaration.")
                     ]

    describe "prerender route validation" $ do
      let makePrerenderRouteDecl name pageName routePath prerenderVal =
            AS.Decl.makeDecl
              AS.Route.Route
                { AS.Route.name,
                  AS.Route.to = AS.Core.Ref.Ref pageName,
                  AS.Route.path = routePath,
                  AS.Route.lazy = Nothing,
                  AS.Route.prerender = prerenderVal
                }

      let makePageDeclWithAuth name authReq =
            AS.Decl.makeDecl
              AS.Page.Page
                { AS.Page.name,
                  AS.Page.component = dummyExtImport,
                  AS.Page.authRequired = authReq
                }

      let makeSpec routePath prerenderVal pageAuthRequired =
            basicAppSpec
              { AS.decls =
                  [ basicAppDecl,
                    makePageDeclWithAuth "PrerenderPage" pageAuthRequired,
                    makePrerenderRouteDecl "PrerenderRoute" "PrerenderPage" routePath prerenderVal,
                    -- Need a basic route too so other validations pass if this is the only route
                    basicRouteDecl
                  ]
              }

      it "returns no error for prerendered route with static path and no auth" $ do
        ASV.validateAppSpec (makeSpec "/about" ["/about"] Nothing) `shouldBe` []

      it "returns an error for prerendered route with dynamic segment" $ do
        let errors = ASV.validateAppSpec (makeSpec "/photo/:photoId" ["/photo/:photoId"] Nothing)
        length errors `shouldBe` 1
        errors `shouldSatisfy` any (("dynamic segments" `isInfixOf`) . show)

      it "returns an error for prerendered route with splat" $ do
        let errors = ASV.validateAppSpec (makeSpec "/files/*" ["/files/*"] Nothing)
        length errors `shouldBe` 1
        errors `shouldSatisfy` any (("dynamic segments" `isInfixOf`) . show)

      it "returns an error for prerendered route with optional segment" $ do
        let errors = ASV.validateAppSpec (makeSpec "/photo/:id/edit?" ["/photo/:id/edit?"] Nothing)
        length errors `shouldBe` 1
        -- Has both : and ?, but we just check at least one error about dynamic segments
        errors `shouldSatisfy` any (("dynamic segments" `isInfixOf`) . show)

      it "returns an error for prerendered route pointing to authRequired page" $ do
        let errors = ASV.validateAppSpec (makeSpec "/dashboard" ["/dashboard"] (Just True))
        -- One error from validateAppAuthIsSetIfAnyPageRequiresAuth (app.auth not set)
        -- and one from validatePrerenderRoutes (prerender + authRequired)
        any (("authRequired" `isInfixOf`) . show) errors `shouldBe` True
        any (("Prerendered routes cannot require authentication" `isInfixOf`) . show) errors `shouldBe` True

      it "returns no error when the prerender list is empty on a dynamic route" $ do
        ASV.validateAppSpec (makeSpec "/photo/:photoId" [] Nothing) `shouldBe` []

      it "returns no error when prerendering concrete instances of a dynamic route" $ do
        ASV.validateAppSpec (makeSpec "/blog/:slug" ["/blog/intro", "/blog/changelog"] Nothing)
          `shouldBe` []

      it "returns an error when a listed prerender path is itself dynamic" $ do
        let errors = ASV.validateAppSpec (makeSpec "/blog/:slug" ["/blog/:slug"] Nothing)
        length errors `shouldBe` 1
        errors `shouldSatisfy` any (("dynamic segments" `isInfixOf`) . show)

      it "returns an error when a listed prerender path does not match the route pattern" $ do
        let errors = ASV.validateAppSpec (makeSpec "/blog/:slug" ["/not-blog/intro"] Nothing)
        length errors `shouldBe` 1
        errors `shouldSatisfy` any (("does not match" `isInfixOf`) . show)

    describe "declaration names validation" $ do
      let testInvalidDeclName makeDecl invalidName = it invalidName $ do
            let decl = makeDecl invalidName
            let errors = ASV.validateAppSpec (basicAppSpec {AS.decls = [basicAppDecl, decl, basicRouteDecl]})
            case errors of
              [err] -> invalidName `isInfixOf` show err `shouldBe` True
              _ -> expectationFailure $ "Expected 1 error, got: " ++ show errors

          testValidDeclName makeDecl validName = it validName $ do
            let decl = makeDecl validName
            let errors = ASV.validateAppSpec (basicAppSpec {AS.decls = [basicAppDecl, decl, basicRouteDecl]})
            errors `shouldBe` []

      describe "returns an error for declaration names which are not valid identifiers" $ do
        testInvalidDeclName makeBasicPageDecl "import"
        testInvalidDeclName makeBasicJobDecl "1st job"
        testInvalidDeclName makeBasicQueryDecl "my-query"
        testInvalidDeclName makeBasicActionDecl "my action"

      it "says in words that a declaration name is empty" $ do
        ASV.validateAppSpec (basicAppSpec {AS.decls = [basicAppDecl, makeBasicPageDecl "", basicRouteDecl]})
          `shouldBe` [ Valid.GenericValidationError $
                         "Please rename: the declaration with an empty name. Each declaration name:\n"
                           ++ "  - must start with a letter or an underscore\n"
                           ++ "  - must contain only letters, numbers, or underscores\n"
                           ++ "  - must not be a Wasp keyword"
                     ]

      it "reports only the empty name, when a declaration has one" $ do
        let unnamedQueryDecl = makeBasicQueryDecl ""
        ASV.validateAppSpec (basicAppSpec {AS.decls = [basicAppDecl, unnamedQueryDecl, unnamedQueryDecl, basicRouteDecl]})
          `shouldSatisfy` all (("the declaration with an empty name" `isInfixOf`) . show)

      describe "returns no error for valid identifiers" $ do
        testValidDeclName makeBasicPageDecl "Import"
        testValidDeclName makeBasicJobDecl "_1stJob"
        testValidDeclName makeBasicQueryDecl "my_query"
        testValidDeclName makeBasicActionDecl "myAction"

      describe "returns an error for capitalized operation and job names" $ do
        testInvalidDeclName makeBasicQueryDecl "MyQuery"
        testInvalidDeclName makeBasicActionDecl "MyAction"
        testInvalidDeclName makeBasicJobDecl "MyJob"

      describe "returns no errors for non-capitalized operation and job names" $ do
        testValidDeclName makeBasicQueryDecl "myQuery"
        testValidDeclName makeBasicActionDecl "myAction"
        testValidDeclName makeBasicJobDecl "myJob"

      describe "returns an error for non-capitalized entity names" $ do
        testInvalidDeclName makeBasicEntityDecl "task"

      describe "returns no errors for capitalized entity names" $ do
        testValidDeclName makeBasicEntityDecl "Task"
  where
    makeIdField name typ =
      Psl.Model.Field
        { Psl.Model.name,
          Psl.Model._type = typ,
          Psl.Model.typeModifiers =
            [],
          Psl.Model.attrs =
            [ Psl.Attribute.Attribute
                { Psl.Attribute.attrName = "id",
                  Psl.Attribute.attrArgs = []
                },
              Psl.Attribute.Attribute
                { Psl.Attribute.attrName = "default",
                  Psl.Attribute.attrArgs =
                    [ Psl.Argument.ArgUnnamed (Psl.Argument.FuncExpr "autoincrement" [])
                    ]
                }
            ]
        }

    basicApp =
      AS.App.App
        { AS.App.name = "TestApp",
          AS.App.wasp =
            AS.Wasp.Wasp
              { AS.Wasp.version = "^" ++ show WV.waspVersion
              },
          AS.App.title = "Test App",
          AS.App.deployment = Nothing,
          AS.App.db =
            Just $
              AS.Db.Db
                { AS.Db.seeds = Nothing,
                  AS.Db.prismaSetupFn = Nothing
                },
          AS.App.server = Nothing,
          AS.App.client = Nothing,
          AS.App.auth = Nothing,
          AS.App.head = Nothing,
          AS.App.emailSender = Nothing,
          AS.App.webSocket = Nothing,
          AS.App.mcp = Nothing
        }

    basicAppDecl = AS.Decl.makeDecl basicApp

    basicPage =
      AS.Page.Page
        { AS.Page.name = basicPageName,
          AS.Page.component =
            AS.ExtImport.ExtImport
              (AS.ExtImport.ExtImportModule "Home")
              (fromJust $ SP.parseRelFileP "pages/Main")
              Nothing,
          AS.Page.authRequired = Nothing
        }

    basicPageName = "TestPage"

    basicPageDecl = makeBasicPageDecl basicPageName

    basicRouteName = "TestRoute"

    basicRouteDecl = makeBasicRouteDecl basicRouteName basicPageName

    makeBasicPageDecl name =
      AS.Decl.makeDecl
        AS.Page.Page
          { AS.Page.name,
            AS.Page.component = dummyExtImport,
            AS.Page.authRequired = Nothing
          }

    makeBasicRouteDecl name pageName =
      AS.Decl.makeDecl
        AS.Route.Route {AS.Route.name, AS.Route.to = AS.Core.Ref.Ref pageName, AS.Route.path = "/test", AS.Route.lazy = Nothing, AS.Route.prerender = []}

    makeBasicActionDecl name =
      AS.Decl.makeDecl
        AS.Action.Action
          { AS.Action.name,
            AS.Action.auth = Nothing,
            AS.Action.entities = Nothing,
            AS.Action.fn = dummyExtImport,
            AS.Action.expose = Nothing
          }

    makeBasicQueryDecl name =
      AS.Decl.makeDecl
        AS.Query.Query
          { AS.Query.name,
            AS.Query.auth = Nothing,
            AS.Query.entities = Nothing,
            AS.Query.fn = dummyExtImport,
            AS.Query.expose = Nothing
          }

    makeBasicApiDecl name route =
      AS.Decl.makeDecl
        AS.Api.Api
          { AS.Api.name,
            AS.Api.fn = dummyExtImport,
            AS.Api.middlewareConfigFn = Nothing,
            AS.Api.entities = Nothing,
            AS.Api.httpRoute = route,
            AS.Api.auth = Nothing
          }

    makeBasicApiNamespaceDecl name path =
      AS.Decl.makeDecl
        AS.ApiNamespace.ApiNamespace
          { AS.ApiNamespace.name,
            AS.ApiNamespace.middlewareConfigFn = dummyExtImport,
            AS.ApiNamespace.path
          }

    makeBasicEntityDecl name =
      AS.Decl.makeDecl
        (AS.Entity.makeEntity $ Psl.Model.Model name $ Psl.Model.Body $ Psl.WithCtx.empty <$> [Psl.Model.ElementField $ makeIdField "id" Psl.Model.String])

    makeBasicJobDecl name =
      AS.Decl.makeDecl
        AS.Job.Job
          { AS.Job.name,
            AS.Job.executor = AS.Job.PgBoss,
            AS.Job.perform =
              AS.Job.Perform
                { AS.Job.fn = dummyExtImport,
                  AS.Job.executorOptions = Nothing
                },
            AS.Job.schedule = Nothing,
            AS.Job.entities = Nothing
          }

    dummyExtImport =
      AS.ExtImport.ExtImport
        (AS.ExtImport.ExtImportModule "Dummy")
        (fromJust $ SP.parseRelFileP "dummy/File")
        Nothing
