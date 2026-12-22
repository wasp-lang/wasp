module Wasp.Generator.SdkGenerator.Server.OAuthG
  ( genOAuth,
    depsRequiredByOAuth,
  )
where

import Data.Aeson (KeyValue ((.=)), object)
import Data.Maybe (fromJust, isJust)
import StrongPath (Dir', File', Path', Rel, Rel', parseRelFile, reldir, relfile, (</>))
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App.Auth qualified as AS.App.Auth
import Wasp.AppSpec.App.Auth qualified as AS.Auth
import Wasp.AppSpec.Valid qualified as AS.Valid
import Wasp.AppSpec.WaspRoutes qualified as WaspRoutes
import Wasp.ExternalConfig.Npm.Dependency qualified as Npm.Dependency
import Wasp.Generator.AuthProviders (discordAuthProvider, getEnabledAuthProvidersJson, gitHubAuthProvider, googleAuthProvider, keycloakAuthProvider, microsoftAuthProvider, slackAuthProvider)
import Wasp.Generator.AuthProviders.Common (fromProviderId)
import Wasp.Generator.AuthProviders.OAuth
  ( OAuthAuthProvider,
    clientOAuthCallbackPath,
    serverExchangeCodeForTokenHandlerPath,
    serverOAuthCallbackHandlerPath,
    serverOAuthLoginHandlerPath,
  )
import Wasp.Generator.AuthProviders.OAuth qualified as OAuth
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.SdkGenerator.Common
  ( SdkTemplatesDir,
    genFileCopy,
    mkTmplFdWithData,
  )
import Wasp.Util ((<++>))

genOAuth :: AS.Auth.Auth -> Generator [FileDraft]
genOAuth auth
  | AS.Auth.isExternalAuthEnabled auth =
      sequence
        [ genIndexTs auth,
          genRedirectHelper,
          genFileCopyInServerOAuth [relfile|oneTimeCode.ts|]
        ]
        <++> genOAuthProvider slackAuthProvider auth.methods.slack
        <++> genOAuthProvider discordAuthProvider auth.methods.discord
        <++> genOAuthProvider googleAuthProvider auth.methods.google
        <++> genOAuthProvider keycloakAuthProvider auth.methods.keycloak
        <++> genOAuthProvider gitHubAuthProvider auth.methods.gitHub
        <++> genOAuthProvider microsoftAuthProvider auth.methods.microsoft
  | otherwise = return []

genIndexTs :: AS.Auth.Auth -> Generator FileDraft
genIndexTs auth =
  return $
    mkTmplFdWithData
      (serverOAuthDirInSdkTemplatesDir </> [relfile|index.ts|])
      tmplData
  where
    tmplData =
      object
        [ "enabledProviders" .= getEnabledAuthProvidersJson auth
        ]

genRedirectHelper :: Generator FileDraft
genRedirectHelper =
  return $
    mkTmplFdWithData
      (serverOAuthDirInSdkTemplatesDir </> [relfile|redirect.ts|])
      tmplData
  where
    tmplData =
      object
        [ "authPath" .= WaspRoutes.authPath,
          "serverOAuthCallbackHandlerPath" .= serverOAuthCallbackHandlerPath,
          "clientOAuthCallbackPath" .= clientOAuthCallbackPath,
          "serverOAuthLoginHandlerPath" .= serverOAuthLoginHandlerPath,
          "serverExchangeCodeForTokenHandlerPath" .= serverExchangeCodeForTokenHandlerPath
        ]

genOAuthProvider ::
  OAuthAuthProvider ->
  Maybe AS.Auth.ExternalAuthConfig ->
  Generator [FileDraft]
genOAuthProvider provider maybeUserConfig
  | isJust maybeUserConfig = sequence [genOAuthConfig provider]
  | otherwise = return []

genOAuthConfig ::
  OAuthAuthProvider ->
  Generator FileDraft
genOAuthConfig provider =
  return $
    mkTmplFdWithData
      (serverOAuthDirInSdkTemplatesDir </> [reldir|providers|] </> providerTsFile)
      tmplData
  where
    tmplData =
      object
        [ "providerId" .= fromProviderId provider.providerId,
          "displayName" .= provider.displayName
        ]

    providerTsFile = fromJust $ parseRelFile $ fromProviderId provider.providerId ++ ".ts"

depsRequiredByOAuth :: AppSpec -> [Npm.Dependency.Dependency]
depsRequiredByOAuth spec =
  [Npm.Dependency.make ("arctic", "^1.2.1") | any AS.App.Auth.isExternalAuthEnabled maybeAuth]
  where
    maybeAuth = (AS.Valid.getApp spec).auth

serverOAuthDirInSdkTemplatesDir :: Path' (Rel SdkTemplatesDir) Dir'
serverOAuthDirInSdkTemplatesDir = [reldir|server/auth/oauth|]

genFileCopyInServerOAuth :: Path' Rel' File' -> Generator FileDraft
genFileCopyInServerOAuth = genFileCopy . (serverOAuthDirInSdkTemplatesDir </>)
