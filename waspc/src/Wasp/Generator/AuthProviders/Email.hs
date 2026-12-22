module Wasp.Generator.AuthProviders.Email
  ( serverLoginUrl,
    serverSignupUrl,
    serverRequestPasswordResetUrl,
    serverResetPasswordUrl,
    serverVerifyEmailUrl,
    EmailAuthProvider (..),
  )
where

import Wasp.AppSpec.WaspRoutes qualified as WaspRoutes
import Wasp.Generator.AuthProviders.Common (ProviderId, fromProviderId)

data EmailAuthProvider = EmailAuthProvider
  { -- Unique identifier of the auth provider
    providerId :: ProviderId,
    -- Used for pretty printing
    displayName :: String
  }

serverLoginUrl :: EmailAuthProvider -> String
serverLoginUrl provider = WaspRoutes.authPath ++ "/" ++ fromProviderId provider.providerId ++ "/login"

serverSignupUrl :: EmailAuthProvider -> String
serverSignupUrl provider = WaspRoutes.authPath ++ "/" ++ fromProviderId provider.providerId ++ "/signup"

serverRequestPasswordResetUrl :: EmailAuthProvider -> String
serverRequestPasswordResetUrl provider = WaspRoutes.authPath ++ "/" ++ fromProviderId provider.providerId ++ "/request-password-reset"

serverResetPasswordUrl :: EmailAuthProvider -> String
serverResetPasswordUrl provider = WaspRoutes.authPath ++ "/" ++ fromProviderId provider.providerId ++ "/reset-password"

serverVerifyEmailUrl :: EmailAuthProvider -> String
serverVerifyEmailUrl provider = WaspRoutes.authPath ++ "/" ++ fromProviderId provider.providerId ++ "/verify-email"
