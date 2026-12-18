module Wasp.Generator.ServerGenerator.Auth.OAuthAuthG
  ( genOAuthAuth,
    waspLibsRequiredByOAuth,
  )
where

import Data.Aeson (object, (.=))
import Data.Maybe (fromJust, isJust)
import StrongPath
  ( Dir,
    File',
    Path,
    Path',
    Posix,
    Rel,
    reldir,
    reldirP,
    relfile,
    (</>),
  )
import StrongPath qualified as SP
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App.Auth qualified as AS.Auth
import Wasp.AppSpec.Valid qualified as AS.Valid
import Wasp.Generator.AuthProviders
  ( discordAuthProvider,
    gitHubAuthProvider,
    googleAuthProvider,
    keycloakAuthProvider,
    microsoftAuthProvider,
    slackAuthProvider,
  )
import Wasp.Generator.AuthProviders.Common (fromProviderId)
import Wasp.Generator.AuthProviders.OAuth (OAuthAuthProvider)
import Wasp.Generator.AuthProviders.OAuth qualified as OAuth
import Wasp.Generator.DbGenerator.Auth qualified as DbAuth
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.ServerGenerator.Common (ServerTemplatesSrcDir)
import Wasp.Generator.ServerGenerator.Common qualified as C
import Wasp.Generator.ServerGenerator.JsImport (extImportToImportJson)
import Wasp.Generator.WaspLibs.AvailableLibs qualified as WaspLibs
import Wasp.Generator.WaspLibs.WaspLib (WaspLib)
import Wasp.Util ((<++>))
import Wasp.Util qualified as Util

genOAuthAuth :: AS.Auth.Auth -> Generator [FileDraft]
genOAuthAuth auth
  | AS.Auth.isExternalAuthEnabled auth =
      genOAuthHelpers auth
        <++> genOAuthProvider slackAuthProvider auth.methods.slack
        <++> genOAuthProvider discordAuthProvider auth.methods.discord
        <++> genOAuthProvider googleAuthProvider auth.methods.google
        <++> genOAuthProvider keycloakAuthProvider auth.methods.keycloak
        <++> genOAuthProvider gitHubAuthProvider auth.methods.gitHub
        <++> genOAuthProvider microsoftAuthProvider auth.methods.microsoft
  | otherwise = return []

waspLibsRequiredByOAuth :: AS.AppSpec -> [WaspLib]
waspLibsRequiredByOAuth spec =
  [WaspLibs.authLib | (AS.Auth.isExternalAuthEnabled <$> maybeAuth) == Just True]
  where
    maybeAuth = (AS.Valid.getApp spec).auth

genOAuthHelpers :: AS.Auth.Auth -> Generator [FileDraft]
genOAuthHelpers auth =
  sequence
    [ genTypes auth,
      genUser,
      return $ C.mkSrcTmplFd [relfile|auth/providers/oauth/handler.ts|],
      return $ C.mkSrcTmplFd [relfile|auth/providers/oauth/state.ts|],
      return $ C.mkSrcTmplFd [relfile|auth/providers/oauth/cookies.ts|],
      return $ C.mkSrcTmplFd [relfile|auth/providers/oauth/config.ts|],
      return $ C.mkSrcTmplFd [relfile|auth/providers/oauth/oneTimeCode.ts|]
    ]

genUser :: Generator FileDraft
genUser = return $ C.mkTmplFdWithData tmplFile (Just tmplData)
  where
    tmplFile = C.srcDirInServerTemplatesDir </> [relfile|auth/providers/oauth/user.ts|]
    tmplData =
      object
        [ "authEntityUpper" .= (DbAuth.authEntityName :: String),
          "authIdentityEntityLower" .= (Util.toLowerFirst DbAuth.authIdentityEntityName :: String),
          "authFieldOnAuthIdentityEntityName" .= (DbAuth.authFieldOnAuthIdentityEntityName :: String),
          "userFieldOnAuthEntityName" .= (DbAuth.userFieldOnAuthEntityName :: String)
        ]

genTypes :: AS.Auth.Auth -> Generator FileDraft
genTypes auth = return $ C.mkTmplFdWithData tmplFile (Just tmplData)
  where
    tmplFile = C.srcDirInServerTemplatesDir </> [relfile|auth/providers/oauth/types.ts|]
    tmplData = object ["userEntityName" .= userEntityName]
    userEntityName = AS.refName auth.userEntity

genOAuthProvider ::
  OAuthAuthProvider ->
  Maybe AS.Auth.ExternalAuthConfig ->
  Generator [FileDraft]
genOAuthProvider provider maybeUserConfig
  | isJust maybeUserConfig =
      sequence
        [ genOAuthConfig provider maybeUserConfig $ [reldir|auth/providers/config|] </> providerTsFile
        ]
  | otherwise = return []
  where
    providerTsFile :: Path' (Rel ()) File'
    providerTsFile = fromJust $ SP.parseRelFile $ providerId ++ ".ts"

    providerId = fromProviderId provider.providerId

-- Used to generate the specific provider config based on the generic oauth.ts file.
-- The config receives everything: auth info, npm packages, user defined imports and env variables.
-- It's all in one config file.
genOAuthConfig ::
  OAuthAuthProvider ->
  Maybe AS.Auth.ExternalAuthConfig ->
  Path' (Rel ServerTemplatesSrcDir) File' ->
  Generator FileDraft
genOAuthConfig provider maybeUserConfig pathToConfigTmpl = return $ C.mkTmplFdWithData tmplFile (Just tmplData)
  where
    tmplFile = C.srcDirInServerTemplatesDir </> pathToConfigTmpl
    tmplData =
      object
        [ "providerId" .= fromProviderId provider.providerId,
          "displayName" .= provider.displayName,
          "requiredScopes" .= OAuth.scopeStr provider,
          "configFn" .= extImportToImportJson relPathFromAuthConfigToServerSrcDir maybeConfigFn,
          "userSignupFields" .= extImportToImportJson relPathFromAuthConfigToServerSrcDir maybeUserSignupFields
        ]
    maybeConfigFn = AS.Auth.configFn =<< maybeUserConfig
    maybeUserSignupFields = (.userSignupFields) =<< maybeUserConfig

    relPathFromAuthConfigToServerSrcDir :: Path Posix (Rel importLocation) (Dir C.ServerSrcDir)
    relPathFromAuthConfigToServerSrcDir = [reldirP|../../../|]
