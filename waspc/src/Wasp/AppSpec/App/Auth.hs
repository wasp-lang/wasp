{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}

module Wasp.AppSpec.App.Auth
  ( Auth (..),
    AuthMethods (..),
    ExternalAuthConfig (..),
    EmailAuthConfig (..),
    UsernameAndPasswordConfig (..),
    isUsernameAndPasswordAuthEnabled,
    isExternalAuthEnabled,
    isSlackAuthEnabled,
    isDiscordAuthEnabled,
    isGoogleAuthEnabled,
    isKeycloakAuthEnabled,
    isGitHubAuthEnabled,
    isMicrosoftAuthEnabled,
    isEmailAuthEnabled,
    enabledAuthMethodNames,
    userSignupFieldsForEmailAuth,
    userSignupFieldsForUsernameAuth,
    userSignupFieldsForExternalAuth,
    getPasswordValidationSchema,
    authUserIdentitiesFieldName,
    authUserGetFirstProviderUserIdFieldName,
    authUserReservedFieldNames,
  )
where

import Control.Applicative ((<|>))
import Data.Aeson (FromJSON, ToJSON)
import Data.Data (Data)
import Data.Maybe (isJust)
import GHC.Generics (Generic)
import Wasp.AppSpec.App.Auth.EmailVerification (EmailVerificationConfig)
import Wasp.AppSpec.App.Auth.PasswordReset (PasswordResetConfig)
import Wasp.AppSpec.App.EmailSender (EmailFromField)
import Wasp.AppSpec.Core.Ref (Ref)
import Wasp.AppSpec.Entity (Entity)
import Wasp.AppSpec.ExtImport (ExtImport)

data Auth = Auth
  { userEntity :: Ref Entity,
    methods :: AuthMethods,
    onAuthFailedRedirectTo :: String,
    onAuthSucceededRedirectTo :: Maybe String,
    onBeforeSignup :: Maybe ExtImport,
    onAfterSignup :: Maybe ExtImport,
    onAfterEmailVerified :: Maybe ExtImport,
    onBeforeOAuthRedirect :: Maybe ExtImport,
    onBeforeLogin :: Maybe ExtImport,
    onAfterLogin :: Maybe ExtImport
  }
  deriving (Show, Eq, Data, Generic, FromJSON, ToJSON)

data AuthMethods = AuthMethods
  { usernameAndPassword :: Maybe UsernameAndPasswordConfig,
    slack :: Maybe ExternalAuthConfig,
    discord :: Maybe ExternalAuthConfig,
    google :: Maybe ExternalAuthConfig,
    gitHub :: Maybe ExternalAuthConfig,
    keycloak :: Maybe ExternalAuthConfig,
    microsoft :: Maybe ExternalAuthConfig,
    email :: Maybe EmailAuthConfig
  }
  deriving (Show, Eq, Data, Generic, FromJSON, ToJSON)

data UsernameAndPasswordConfig = UsernameAndPasswordConfig
  { userSignupFields :: Maybe ExtImport,
    passwordValidationSchema :: Maybe ExtImport
  }
  deriving (Show, Eq, Data, Generic, FromJSON, ToJSON)

data ExternalAuthConfig = ExternalAuthConfig
  { configFn :: Maybe ExtImport,
    userSignupFields :: Maybe ExtImport
  }
  deriving (Show, Eq, Data, Generic, FromJSON, ToJSON)

data EmailAuthConfig = EmailAuthConfig
  { userSignupFields :: Maybe ExtImport,
    passwordValidationSchema :: Maybe ExtImport,
    fromField :: EmailFromField,
    emailVerification :: EmailVerificationConfig,
    passwordReset :: PasswordResetConfig
  }
  deriving (Show, Eq, Data, Generic, FromJSON, ToJSON)

isUsernameAndPasswordAuthEnabled :: Auth -> Bool
isUsernameAndPasswordAuthEnabled = isJust . usernameAndPassword . methods

isExternalAuthEnabled :: Auth -> Bool
isExternalAuthEnabled auth =
  any
    ($ auth)
    -- NOTE: Make sure to add new external auth methods here.
    [ isSlackAuthEnabled,
      isDiscordAuthEnabled,
      isGoogleAuthEnabled,
      isGitHubAuthEnabled,
      isKeycloakAuthEnabled,
      isMicrosoftAuthEnabled
    ]

isSlackAuthEnabled :: Auth -> Bool
isSlackAuthEnabled = isJust . slack . methods

isDiscordAuthEnabled :: Auth -> Bool
isDiscordAuthEnabled = isJust . discord . methods

isGoogleAuthEnabled :: Auth -> Bool
isGoogleAuthEnabled = isJust . google . methods

isKeycloakAuthEnabled :: Auth -> Bool
isKeycloakAuthEnabled = isJust . keycloak . methods

isGitHubAuthEnabled :: Auth -> Bool
isGitHubAuthEnabled = isJust . gitHub . methods

isMicrosoftAuthEnabled :: Auth -> Bool
isMicrosoftAuthEnabled = isJust . microsoft . methods

isEmailAuthEnabled :: Auth -> Bool
isEmailAuthEnabled = isJust . email . methods

-- | Name of the field Wasp adds to `AuthUser` with auth provider data.
authUserIdentitiesFieldName :: String
authUserIdentitiesFieldName = "identities"

-- | Name of the field Wasp adds to `AuthUser` for getting any provider user ID.
authUserGetFirstProviderUserIdFieldName :: String
authUserGetFirstProviderUserIdFieldName = "getFirstProviderUserId"

-- | Names user entities can't use because Wasp adds fields with those names to `AuthUser`.
authUserReservedFieldNames :: [String]
authUserReservedFieldNames =
  [ authUserIdentitiesFieldName,
    authUserGetFirstProviderUserIdFieldName
  ]

-- | Names of the auth methods enabled in the app, as the user knows them.
enabledAuthMethodNames :: AuthMethods -> [String]
enabledAuthMethodNames authMethods =
  [ methodName
  | (methodName, isEnabled) <-
      -- NOTE: Make sure to add new auth methods here.
      [ ("usernameAndPassword", isJust $ usernameAndPassword authMethods),
        ("slack", isJust $ slack authMethods),
        ("discord", isJust $ discord authMethods),
        ("google", isJust $ google authMethods),
        ("gitHub", isJust $ gitHub authMethods),
        ("keycloak", isJust $ keycloak authMethods),
        ("microsoft", isJust $ microsoft authMethods),
        ("email", isJust $ email authMethods)
      ],
    isEnabled
  ]

-- These helper functions are used to avoid ambiguity when using the
-- `userSignupFields` function (otherwise we need to use DuplicateRecordFields
-- and OverloadedRecordDot extension in each module that uses them).
userSignupFieldsForEmailAuth :: EmailAuthConfig -> Maybe ExtImport
userSignupFieldsForEmailAuth = (.userSignupFields)

userSignupFieldsForUsernameAuth :: UsernameAndPasswordConfig -> Maybe ExtImport
userSignupFieldsForUsernameAuth = (.userSignupFields)

userSignupFieldsForExternalAuth :: ExternalAuthConfig -> Maybe ExtImport
userSignupFieldsForExternalAuth = (.userSignupFields)

-- | Only one local auth method can be enabled, so at most one schema exists.
getPasswordValidationSchema :: Auth -> Maybe ExtImport
getPasswordValidationSchema auth = emailSchema <|> usernameSchema
  where
    emailSchema = email (methods auth) >>= (.passwordValidationSchema)
    usernameSchema = usernameAndPassword (methods auth) >>= (.passwordValidationSchema)
