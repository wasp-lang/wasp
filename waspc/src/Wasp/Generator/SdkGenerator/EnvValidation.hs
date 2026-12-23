module Wasp.Generator.SdkGenerator.EnvValidation
  ( genEnvValidation,
    depsRequiredByEnvValidation,
  )
where

import Data.Aeson (KeyValue ((.=)), object)
import Data.Maybe (isJust)
import StrongPath (relfile)
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App.Client qualified as AS.App.Client
import Wasp.AppSpec.App.Server qualified as AS.App.Server
import Wasp.AppSpec.Valid (getApp, isMcpEnabled)
import Wasp.ExternalConfig.Npm.Dependency qualified as Npm.Dependency
import Wasp.Generator.AuthProviders qualified as AuthProviders
import Wasp.Generator.EmailSenders qualified as EmailSenders
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.SdkGenerator.Common (genFileCopy, mkTmplFdWithData)
import Wasp.Generator.SdkGenerator.JsImport (extImportToImportJson)
import Wasp.Generator.ServerGenerator.AuthG qualified as AuthG
import Wasp.Generator.ServerGenerator.Common qualified as Server
import Wasp.Generator.ServerGenerator.McpG qualified as McpG
import Wasp.Generator.WebAppGenerator.Common qualified as WebApp
import Wasp.Project.Db qualified as Db
import Wasp.Util ((<++>))

genEnvValidation :: AppSpec -> Generator [FileDraft]
genEnvValidation spec =
  genSharedEnvFiles
    <++> genServerEnvFiles spec
    <++> genClientEnvFiles spec

genSharedEnvFiles :: Generator [FileDraft]
genSharedEnvFiles =
  sequence
    [genFileCopy [relfile|env/index.ts|]]

genServerEnvFiles :: AppSpec -> Generator [FileDraft]
genServerEnvFiles spec = sequence [genServerEnv spec]

genClientEnvFiles :: AppSpec -> Generator [FileDraft]
genClientEnvFiles spec =
  sequence
    [ genClientEnvSchema spec,
      genFileCopy [relfile|client/env.ts|]
    ]

genServerEnv :: AppSpec -> Generator FileDraft
genServerEnv spec = return $ mkTmplFdWithData [relfile|server/env.ts|] tmplData
  where
    tmplData =
      object
        [ "isAuthEnabled" .= isJust maybeAuth,
          "clientUrlEnvVarName" .= Server.clientUrlEnvVarName,
          "serverUrlEnvVarName" .= Server.serverUrlEnvVarName,
          "jwtSecretEnvVarName" .= AuthG.jwtSecretEnvVarName,
          "databaseUrlEnvVarName" .= Db.databaseUrlEnvVarName,
          "serverPortEnvVarName" .= Server.serverPortEnvVarName,
          "enabledAuthProviders" .= (AuthProviders.getEnabledAuthProvidersJson <$> maybeAuth),
          "isEmailSenderEnabled" .= isJust maybeEmailSender,
          "enabledEmailSenders" .= (EmailSenders.getEnabledEmailProvidersJson <$> maybeEmailSender),
          "envValidationSchema" .= extImportToImportJson maybeEnvValidationSchema,
          "isMcpEnabled" .= isMcpEnabled spec,
          "mcpSecretEnvVarName" .= McpG.mcpSecretEnvVarName
        ]
    maybeAuth = app.auth
    maybeEmailSender = app.emailSender
    maybeEnvValidationSchema = app.server >>= AS.App.Server.envValidationSchema
    app = getApp spec

genClientEnvSchema :: AppSpec -> Generator FileDraft
genClientEnvSchema spec = return $ mkTmplFdWithData tmplPath tmplData
  where
    tmplPath = [relfile|client/env/schema.ts|]
    tmplData =
      object
        [ "serverUrlEnvVarName" .= WebApp.serverUrlEnvVarName,
          "envValidationSchema" .= extImportToImportJson maybeEnvValidationSchema
        ]
    maybeEnvValidationSchema = app.client >>= AS.App.Client.envValidationSchema
    app = getApp spec

depsRequiredByEnvValidation :: [Npm.Dependency.Dependency]
depsRequiredByEnvValidation =
  Npm.Dependency.fromList
    [ ("zod", "^4.6.7")
    ]
