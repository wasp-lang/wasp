module Wasp.Generator.SdkGenerator.AuthG
  ( genAuth,
  )
where

import Data.Aeson (object, (.=))
import Data.Maybe (isJust)
import StrongPath (Dir', Path', Rel, reldir, relfile, (</>))
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App.Auth qualified as AS.Auth
import Wasp.AppSpec.Valid (getApp)
import Wasp.AppSpec.WaspRoutes qualified as WaspRoutes
import Wasp.Generator.AuthProviders qualified as AuthProviders
import Wasp.Generator.Common (makeJsArrayFromHaskellList)
import Wasp.Generator.DbGenerator.Auth qualified as DbAuth
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.SdkGenerator.Auth.AuthFormsG (genAuthForms)
import Wasp.Generator.SdkGenerator.Auth.EmailAuthG (genEmailAuth)
import Wasp.Generator.SdkGenerator.Auth.OAuthAuthG (genOAuthAuth)
import Wasp.Generator.SdkGenerator.Auth.UsernameAndPasswordAuthG (genUsernameAndPasswordAuth)
import Wasp.Generator.SdkGenerator.Common
  ( SdkTemplatesDir,
    mkTmplFdWithData,
  )
import Wasp.Generator.SdkGenerator.JsImport (extImportToImportJson)
import Wasp.Util ((<++>))

genAuth :: AppSpec -> Generator [FileDraft]
genAuth spec =
  case maybeAuth of
    Nothing -> return []
    Just auth ->
      -- shared stuff
      sequence
        [ genUserTs auth,
          genValidationTs auth,
          genIndexTs auth,
          genProvidersTypes auth,
          genProvidersIndex auth
        ]
        -- client stuff
        <++> sequence
          [ genLogout,
            genUseAuth auth
          ]
        <++> genAuthForms auth maybeEmailSender
        <++> genUsernameAndPasswordAuth auth
        <++> genOAuthAuth auth
        <++> genEmailAuth auth
  where
    maybeEmailSender = app.emailSender
    maybeAuth = app.auth
    app = getApp spec

genValidationTs :: AS.Auth.Auth -> Generator FileDraft
genValidationTs auth =
  return $ mkTmplFdWithData (authDirInSdkTemplatesDir </> [relfile|validation.ts|]) tmplData
  where
    tmplData = object ["passwordValidationSchema" .= extImportToImportJson (AS.Auth.getPasswordValidationSchema auth)]

-- | Generates React hook that Wasp developer can use in a component to get
--   access to the currently logged in user (and check whether user is logged in
--   or not).
genUseAuth :: AS.Auth.Auth -> Generator FileDraft
genUseAuth auth =
  return $
    mkTmplFdWithData
      (authDirInSdkTemplatesDir </> [relfile|useAuth.ts|])
      tmplData
  where
    tmplData =
      object
        [ "getMePath" .= (WaspRoutes.authPath ++ "/me"),
          "entitiesGetMeDependsOn" .= makeJsArrayFromHaskellList [userEntityName]
        ]
    userEntityName = AS.refName auth.userEntity

genLogout :: Generator FileDraft
genLogout =
  return $
    mkTmplFdWithData
      (authDirInSdkTemplatesDir </> [relfile|logout.ts|])
      (object ["logoutPath" .= (WaspRoutes.authPath ++ "/logout")])

genUserTs :: AS.Auth.Auth -> Generator FileDraft
genUserTs auth =
  return $
    mkTmplFdWithData
      (authDirInSdkTemplatesDir </> [relfile|user.ts|])
      tmplData
  where
    tmplData =
      object
        [ "userEntityName" .= userEntityName,
          "authEntityName" .= DbAuth.authEntityName,
          "authFieldOnUserEntityName" .= DbAuth.authFieldOnUserEntityName,
          "authIdentityEntityName" .= DbAuth.authIdentityEntityName,
          "identitiesFieldOnAuthEntityName" .= DbAuth.identitiesFieldOnAuthEntityName,
          "enabledProviders" .= AuthProviders.getEnabledAuthProvidersJson auth
        ]
    userEntityName = AS.refName auth.userEntity

genIndexTs :: AS.Auth.Auth -> Generator FileDraft
genIndexTs auth =
  return $
    mkTmplFdWithData
      (authDirInSdkTemplatesDir </> [relfile|index.ts|])
      tmplData
  where
    tmplData =
      object
        [ "isEmailAuthEnabled" .= isEmailAuthEnabled,
          "isUsernameAndPasswordAuthEnabled" .= isUsernameAndPasswordAuthEnabled
        ]
    isEmailAuthEnabled = AS.Auth.isEmailAuthEnabled auth
    isUsernameAndPasswordAuthEnabled = AS.Auth.isUsernameAndPasswordAuthEnabled auth

genProvidersIndex :: AS.Auth.Auth -> Generator FileDraft
genProvidersIndex auth =
  return $
    mkTmplFdWithData
      (authDirInSdkTemplatesDir </> [relfile|providers/index.ts|])
      tmplData
  where
    tmplData =
      object
        [ "isEmailUserSignupFieldsDefined" .= isJust emailUserSignupFields,
          "isUsernameAndPasswordUserSignupFieldsDefined" .= isJust usernameAndPasswordUserSignupFields
        ]
    emailUserSignupFields = authMethods.email >>= (.userSignupFields)
    usernameAndPasswordUserSignupFields = authMethods.usernameAndPassword >>= (.userSignupFields)
    authMethods = auth.methods

genProvidersTypes :: AS.Auth.Auth -> Generator FileDraft
genProvidersTypes auth =
  return $
    mkTmplFdWithData
      (authDirInSdkTemplatesDir </> [relfile|providers/types.ts|])
      tmplData
  where
    tmplData =
      object
        [ "userEntityUpper" .= (userEntityName :: String),
          "isEmailUserSignupFieldsDefined" .= isJust emailUserSignupFields,
          "isUsernameAndPasswordUserSignupFieldsDefined" .= isJust usernameAndPasswordUserSignupFields
        ]
    userEntityName = AS.refName auth.userEntity
    emailUserSignupFields = authMethods.email >>= (.userSignupFields)
    usernameAndPasswordUserSignupFields = authMethods.usernameAndPassword >>= (.userSignupFields)
    authMethods = auth.methods

authDirInSdkTemplatesDir :: Path' (Rel SdkTemplatesDir) Dir'
authDirInSdkTemplatesDir = [reldir|auth|]
