module Wasp.Generator.SdkGenerator.AuthG
  ( genAuth,
  )
where

import Data.Aeson (object, (.=))
import Data.Maybe (isJust)
import StrongPath (Dir', File', Path', Rel, Rel', reldir, relfile, (</>))
import Wasp.AppSpec (AppSpec)
import qualified Wasp.AppSpec as AS
import qualified Wasp.AppSpec.App as AS.App
import qualified Wasp.AppSpec.App.Auth as AS.Auth
import Wasp.AppSpec.Valid (getApp)
import qualified Wasp.Generator.AuthProviders as AuthProviders
import Wasp.Generator.Common (makeJsArrayFromHaskellList)
import qualified Wasp.Generator.DbGenerator.Auth as DbAuth
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.SdkGenerator.Auth.AuthFormsG (genAuthForms)
import Wasp.Generator.SdkGenerator.Auth.EmailAuthG (genEmailAuth)
import Wasp.Generator.SdkGenerator.Auth.OAuthAuthG (genOAuthAuth)
import Wasp.Generator.SdkGenerator.Auth.UsernameAndPasswordAuthG (genUsernameAndPasswordAuth)
import Wasp.Generator.SdkGenerator.Common
  ( SdkTemplatesDir,
    genFileCopy,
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
          genProvdersIndex auth
        ]
        -- client stuff
        <++> sequence
          [ genFileCopyInAuth [relfile|logout.ts|],
            genUseAuth auth
          ]
        <++> genAuthForms auth maybeEmailSender
        <++> genUsernameAndPasswordAuth auth
        <++> genOAuthAuth auth
        <++> genEmailAuth auth
  where
    maybeEmailSender = AS.App.emailSender app
    maybeAuth = AS.App.auth app
    app = getApp spec

genValidationTs :: AS.Auth.Auth -> Generator FileDraft
genValidationTs auth =
  return $ mkTmplFdWithData (authDirInSdkTemplatesDir </> [relfile|validation.ts|]) tmplData
  where
    tmplData = object ["passwordValidationSchema" .= extImportToImportJson (AS.Auth.getPasswordValidationSchema auth)]

-- | Generates React hook that Wasp developer can use in a component to get
--   access to the currently logged in user (and check whether user is logged in
--   ot not).
genUseAuth :: AS.Auth.Auth -> Generator FileDraft
genUseAuth auth =
  return $
    mkTmplFdWithData
      (authDirInSdkTemplatesDir </> [relfile|useAuth.ts|])
      tmplData
  where
    tmplData = object ["entitiesGetMeDependsOn" .= makeJsArrayFromHaskellList [userEntityName]]
    userEntityName = AS.refName $ AS.Auth.userEntity auth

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
          "authUserIdentitiesFieldName" .= AS.Auth.authUserIdentitiesFieldName,
          "authUserGetFirstProviderUserIdFieldName" .= AS.Auth.authUserGetFirstProviderUserIdFieldName,
          "enabledProviders" .= AuthProviders.getEnabledAuthProvidersJson auth
        ]
    userEntityName = AS.refName $ AS.Auth.userEntity auth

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

genProvdersIndex :: AS.Auth.Auth -> Generator FileDraft
genProvdersIndex auth =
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
    emailUserSignupFields = AS.Auth.email authMethods >>= AS.Auth.userSignupFieldsForEmailAuth
    usernameAndPasswordUserSignupFields = AS.Auth.usernameAndPassword authMethods >>= AS.Auth.userSignupFieldsForUsernameAuth
    authMethods = AS.Auth.methods auth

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
    userEntityName = AS.refName $ AS.Auth.userEntity auth
    emailUserSignupFields = AS.Auth.email authMethods >>= AS.Auth.userSignupFieldsForEmailAuth
    usernameAndPasswordUserSignupFields = AS.Auth.usernameAndPassword authMethods >>= AS.Auth.userSignupFieldsForUsernameAuth
    authMethods = AS.Auth.methods auth

authDirInSdkTemplatesDir :: Path' (Rel SdkTemplatesDir) Dir'
authDirInSdkTemplatesDir = [reldir|auth|]

genFileCopyInAuth :: Path' Rel' File' -> Generator FileDraft
genFileCopyInAuth =
  genFileCopy . (authDirInSdkTemplatesDir </>)
