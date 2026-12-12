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
    getPasswordValidationSchema,
    userEntityIdFieldName,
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

-- | Required name of the auth user entity's @id field.
-- The auth SDK assumes this name (e.g. AuthUser.id); other names break auth.
userEntityIdFieldName :: String
userEntityIdFieldName = "id"

-- | Names of the auth methods enabled in the app, as the user knows them.
enabledAuthMethodNames :: AuthMethods -> [String]
enabledAuthMethodNames authMethods =
  [ methodName
  | (methodName, isEnabled) <-
      -- NOTE: Make sure to add new auth methods here.
      [ ("usernameAndPassword", isJust authMethods.usernameAndPassword),
        ("slack", isJust authMethods.slack),
        ("discord", isJust authMethods.discord),
        ("google", isJust authMethods.google),
        ("gitHub", isJust authMethods.gitHub),
        ("keycloak", isJust authMethods.keycloak),
        ("microsoft", isJust authMethods.microsoft),
        ("email", isJust authMethods.email)
      ],
    isEnabled
  ]

-- | Only one local auth method can be enabled, so at most one schema exists.
getPasswordValidationSchema :: Auth -> Maybe ExtImport
getPasswordValidationSchema auth = emailSchema <|> usernameSchema
  where
    emailSchema = auth.methods.email >>= (.passwordValidationSchema)
    usernameSchema = auth.methods.usernameAndPassword >>= (.passwordValidationSchema)
