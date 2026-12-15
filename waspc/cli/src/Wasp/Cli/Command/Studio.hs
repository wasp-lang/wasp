module Wasp.Cli.Command.Studio
  ( studio,
  )
where

import Control.Arrow ()
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (object, (.=))
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.ByteString.Lazy qualified as BSL
import Data.List (intercalate)
import Data.Maybe (fromMaybe, isJust)
import Network.Socket (PortNumber)
import Options.Applicative qualified as Opt
import StrongPath (relfile, (</>))
import StrongPath qualified as SP
import StrongPath.Operations ()
import System.Directory qualified as Dir
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.Api qualified as AS.Api
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App.Auth qualified as AS.App.Auth
import Wasp.AppSpec.Entity qualified as AS.Entity
import Wasp.AppSpec.Job qualified as AS.Job
import Wasp.AppSpec.Operation (Operation (..))
import Wasp.AppSpec.Operation qualified as Operation
import Wasp.AppSpec.Page qualified as AS.Page
import Wasp.AppSpec.Route qualified as AS.Route
import Wasp.AppSpec.Valid qualified as ASV
import Wasp.Cli.Command (Command, require, singleProblemError)
import Wasp.Cli.Command.Call (Arguments)
import Wasp.Cli.Command.Compile (analyze)
import Wasp.Cli.Command.Message (cliSendMessageC)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.Command.Require.ValidNodeAndPackageManager (ValidNodeAndProjectPackageManager (ValidNodeAndProjectPackageManager))
import Wasp.Cli.Command.Require.WaspSpecAvailable (WaspSpecAvailable (WaspSpecAvailable))
import Wasp.Cli.Port (resolvePort)
import Wasp.Cli.Util.Parser (ArgsParser (..), withArguments)
import Wasp.Cli.Util.PortArgument (portParser)
import Wasp.Message qualified as Msg
import Wasp.Project.Common (dotWaspDirInWaspProjectDir, generatedAppDirInDotWaspDir)
import Wasp.Project.Studio qualified
import Wasp.Util.TextStyle (styleLiteral)

newtype StudioArgs = StudioArgs
  { port :: Maybe PortNumber
  }

studioArgsParser :: ArgsParser StudioArgs
studioArgsParser =
  ArgsParser "wasp studio" $
    StudioArgs
      <$> Opt.optional (portParser "port" ("Port to run Wasp Studio on (default: " ++ show defaultStudioPort ++ ")"))

studio :: Arguments -> Command ()
studio = withArguments studioArgsParser $ \args -> do
  ValidNodeAndProjectPackageManager <- require
  InWaspProject waspDir <- require
  WaspSpecAvailable <- require

  appSpec <- analyze waspDir
  let app = ASV.getApp appSpec

  let appInfoJson =
        object
          [ "pages"
              .= map
                ( \page ->
                    object
                      [ "name" .= page.name,
                        "authRequired" .= page.authRequired
                        -- "operations" .= [] -- TODO: Add operations that page uses. Not easy.
                      ]
                )
                (AS.getPages appSpec),
            "routes"
              .= map
                ( \route ->
                    object
                      [ "name" .= route.name,
                        "path" .= route.path,
                        "toPage"
                          .= object
                            [ "name" .= (AS.resolveRef appSpec route.to).name
                            ]
                      ]
                )
                (AS.getRoutes appSpec),
            "apis"
              .= map
                ( \api ->
                    object
                      [ "name" .= api.name,
                        "httpRoute"
                          .= let (method, path) = api.httpRoute
                              in object
                                   [ "method" .= show method,
                                     "path" .= path
                                   ],
                        "auth" .= api.auth,
                        "entities" .= getLinkedEntitiesData appSpec api.entities
                      ]
                )
                (AS.getApis appSpec),
            "jobs"
              .= map
                ( \job ->
                    object
                      [ "name" .= job.name,
                        "schedule" .= (AS.Job.cron <$> job.schedule),
                        "entities" .= getLinkedEntitiesData appSpec job.entities
                      ]
                )
                (AS.getJobs appSpec),
            "operations"
              .= map
                ( \operation ->
                    object
                      [ "type" .= case operation of
                          _op@(QueryOp _) -> "query" :: String
                          _op@(ActionOp _) -> "action",
                        "name" .= Operation.getName operation,
                        "entities"
                          .= getLinkedEntitiesData appSpec (Operation.getEntities operation),
                        "auth" .= Operation.getAuth operation
                      ]
                )
                (AS.getOperations appSpec),
            "entities"
              .= map
                ( \entity ->
                    object
                      [ "name" .= AS.Entity.getName entity
                      ]
                )
                (AS.getEntities appSpec),
            "app"
              .= object
                [ "name" .= (app.name :: String),
                  "auth" .= getAuthInfo appSpec app,
                  "db" .= getDbInfo appSpec
                ]
          ]

  let generatedProjectDir =
        waspDir
          </> dotWaspDirInWaspProjectDir
          </> generatedAppDirInDotWaspDir

  let waspStudioDataJsonFilePath = generatedProjectDir </> [relfile|.wasp-studio-data.json|]
  liftIO $ do
    Dir.createDirectoryIfMissing True $ SP.fromAbsDir $ SP.parent waspStudioDataJsonFilePath
    BSL.writeFile (SP.fromAbsFile waspStudioDataJsonFilePath) (encodePretty appInfoJson)

  studioPort <-
    resolvePort
      args.port
      defaultStudioPort
      []
      "Choose a different port with --port, or free up this one."
      "Free at least one of those ports by exiting the program listening on it, or choose the port yourself with --port."

  cliSendMessageC . Msg.Info $
    intercalate
      "\n"
      [ "Starting Wasp Studio...",
        "  URL: " ++ styleLiteral ("http://localhost:" ++ show studioPort),
        "",
        "Wasp Studio visualises your app and lets you understand how different parts of your app are connected."
      ]

  result <- liftIO $ do
    Wasp.Project.Studio.startStudio (SP.toFilePath waspStudioDataJsonFilePath) studioPort

  either (throwError . singleProblemError "Studio command failed") return result
  where
    getLinkedEntitiesData spec entityRefs =
      map
        ( \entity ->
            object ["name" .= AS.Entity.getName entity]
        )
        $ resolveEntities spec entityRefs

    resolveEntities spec entityRefs =
      AS.resolveRef spec <$> fromMaybe [] entityRefs

    getDbInfo spec =
      object
        [ "system" .= show (ASV.getValidDbSystem spec)
        ]

    getAuthInfo spec app = do
      auth <- app.auth
      return $
        object
          [ "userEntity"
              .= object
                [ "name" .= AS.Entity.getName (AS.resolveRef spec auth.userEntity)
                ],
            "methods"
              .= let methods = auth.methods
                  in -- TODO: Make this type safe, so it gives compile time error/warning if
                     --   new field is added to AuthMethods and we haven't covered it here.
                     --   Best to use TH here to generate this object from AuthMethods?
                     concat
                       [ [ "usernameAndPassword"
                         | isJust methods.usernameAndPassword
                         ],
                         [ "slack"
                         | isJust methods.slack
                         ],
                         [ "discord"
                         | isJust methods.discord
                         ],
                         [ "google"
                         | isJust methods.google
                         ],
                         [ "keycloak"
                         | isJust methods.keycloak
                         ],
                         [ "gitHub"
                         | isJust methods.gitHub
                         ],
                         [ "email"
                         | isJust methods.email
                         ]
                       ] ::
                       [String]
          ]

-- | The port Wasp Studio runs on when it isn't given one.
defaultStudioPort :: PortNumber
defaultStudioPort = 4000
