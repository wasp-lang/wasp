module Wasp.Generator.ServerGenerator.AuthG
  ( genAuth,
    depsRequiredByAuth,
    jwtSecretEnvVarName,
  )
where

import Data.Aeson (object, (.=))
import Data.Maybe (fromJust)
import StrongPath
  ( Dir,
    File',
    Path,
    Path',
    Posix,
    Rel,
    reldirP,
    relfile,
    (</>),
  )
import qualified StrongPath as SP
import Wasp.AppSpec (AppSpec)
import qualified Wasp.AppSpec.App as AS.App
import qualified Wasp.AppSpec.App.Auth as AS.Auth
import Wasp.AppSpec.Valid (getApp)
import qualified Wasp.ExternalConfig.Npm.Dependency as Npm.Dependency
import Wasp.Generator.AuthProviders
  ( discordAuthProvider,
    emailAuthProvider,
    gitHubAuthProvider,
    googleAuthProvider,
    keycloakAuthProvider,
    microsoftAuthProvider,
    slackAuthProvider,
    usernameAndPasswordAuthProvider,
  )
import Wasp.Generator.AuthProviders.Common (fromProviderId)
import qualified Wasp.Generator.AuthProviders.Email as EmailProvider
import qualified Wasp.Generator.AuthProviders.OAuth as OAuthProvider
import qualified Wasp.Generator.AuthProviders.UsernameAndPassword as UsernameAndPasswordProvider
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.JsImport (jsImportToImportJson)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.ServerGenerator.Auth.EmailAuthG (genEmailAuth)
import Wasp.Generator.ServerGenerator.Auth.OAuthAuthG (genOAuthAuth)
import Wasp.Generator.ServerGenerator.Auth.UsernameAndPasswordAuthG (genUsernameAndPasswordAuth)
import qualified Wasp.Generator.ServerGenerator.Common as C
import Wasp.Generator.ServerGenerator.JsImport (extImportToAliasedImportJson)
import qualified Wasp.JsImport as JI
import Wasp.Util ((<++>))

genAuth :: AppSpec -> Generator [FileDraft]
genAuth spec = case maybeAuth of
  Nothing -> return []
  Just auth ->
    sequence
      [ genAuthRoutesIndex auth,
        genFileCopy [relfile|routes/auth/me.ts|],
        genFileCopy [relfile|routes/auth/logout.ts|],
        genProvidersIndex auth,
        genAuthHooks auth
      ]
      <++> genUsernameAndPasswordAuth auth
      <++> genOAuthAuth auth
      <++> genEmailAuth spec auth
  where
    maybeAuth = (getApp spec).auth
    genFileCopy = return . C.mkSrcTmplFd

genAuthRoutesIndex :: AS.Auth.Auth -> Generator FileDraft
genAuthRoutesIndex auth = return $ C.mkTmplFdWithDstAndData tmplFile dstFile (Just tmplData)
  where
    tmplFile = C.srcDirInServerTemplatesDir </> SP.castRel authIndexFileInSrcDir
    dstFile = C.serverSrcDirInServerRootDir </> authIndexFileInSrcDir
    tmplData =
      object ["isExternalAuthEnabled" .= AS.Auth.isExternalAuthEnabled auth]

    authIndexFileInSrcDir :: Path' (Rel C.ServerSrcDir) File'
    authIndexFileInSrcDir = [relfile|routes/auth/index.js|]

genProvidersIndex :: AS.Auth.Auth -> Generator FileDraft
genProvidersIndex auth = return $ C.mkTmplFdWithData [relfile|src/auth/providers/index.ts|] (Just tmplData)
  where
    tmplData =
      object
        [ "providers" .= providers,
          "isExternalAuthEnabled" .= AS.Auth.isExternalAuthEnabled auth
        ]

    providers =
      makeConfigImportJson . fromProviderId
        <$> concat
          [ [slackAuthProvider.providerId | AS.Auth.isSlackAuthEnabled auth],
            [discordAuthProvider.providerId | AS.Auth.isDiscordAuthEnabled auth],
            [gitHubAuthProvider.providerId | AS.Auth.isGitHubAuthEnabled auth],
            [googleAuthProvider.providerId | AS.Auth.isGoogleAuthEnabled auth],
            [keycloakAuthProvider.providerId | AS.Auth.isKeycloakAuthEnabled auth],
            [microsoftAuthProvider.providerId | AS.Auth.isMicrosoftAuthEnabled auth],
            [usernameAndPasswordAuthProvider.providerId | AS.Auth.isUsernameAndPasswordAuthEnabled auth],
            [emailAuthProvider.providerId | AS.Auth.isEmailAuthEnabled auth]
          ]

    makeConfigImportJson providerId =
      jsImportToImportJson
        $ Just
        $ JI.JsImport
          { JI.kind = JI.ValueImport,
            JI.path = JI.RelativeImportPath $ [reldirP|./config|] </> (fromJust . SP.parseRelFileP $ providerId <> ".js"),
            JI.name = JI.JsImportModule providerId,
            JI.importAlias = Nothing
          }

genAuthHooks :: AS.Auth.Auth -> Generator FileDraft
genAuthHooks auth = return $ C.mkTmplFdWithData [relfile|src/auth/hooks.ts|] (Just tmplData)
  where
    tmplData =
      object
        [ "onBeforeSignupHook" .= onBeforeSignupHook,
          "onAfterSignupHook" .= onAfterSignupHook,
          "onAfterEmailVerifiedHook" .= onAfterEmailVerifiedHook,
          "onBeforeOAuthRedirectHook" .= onBeforeOAuthRedirectHook,
          "onBeforeLoginHook" .= onBeforeLoginHook,
          "onAfterLoginHook" .= onAfterLoginHook
        ]
    onBeforeSignupHook = extImportToAliasedImportJson "onBeforeSignupHook_ext" relPathToServerSrcDir auth.onBeforeSignup
    onAfterSignupHook = extImportToAliasedImportJson "onAfterSignupHook_ext" relPathToServerSrcDir auth.onAfterSignup
    onAfterEmailVerifiedHook = extImportToAliasedImportJson "onAfterEmailVerifiedHook_ext" relPathToServerSrcDir auth.onAfterEmailVerified
    onBeforeOAuthRedirectHook = extImportToAliasedImportJson "onBeforeOAuthRedirectHook_ext" relPathToServerSrcDir auth.onBeforeOAuthRedirect
    onBeforeLoginHook = extImportToAliasedImportJson "onBeforeLoginHook_ext" relPathToServerSrcDir auth.onBeforeLogin
    onAfterLoginHook = extImportToAliasedImportJson "onAfterLoginHook_ext" relPathToServerSrcDir auth.onAfterLogin

    relPathToServerSrcDir :: Path Posix (Rel importLocation) (Dir C.ServerSrcDir)
    relPathToServerSrcDir = [reldirP|../|]

depsRequiredByAuth :: AppSpec -> [Npm.Dependency.Dependency]
depsRequiredByAuth spec = maybe [] (const authDeps) maybeAuth
  where
    maybeAuth = (getApp spec).auth
    authDeps =
      Npm.Dependency.fromList
        [ ("lucia", "^3.0.1")
        ]

jwtSecretEnvVarName :: String
jwtSecretEnvVarName = "JWT_SECRET"
