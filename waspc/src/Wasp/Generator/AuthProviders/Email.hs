module Wasp.Generator.AuthProviders.Email
  ( serverLoginUrl,
    serverSignupUrl,
    serverRequestPasswordResetUrl,
    serverResetPasswordUrl,
    serverVerifyEmailUrl,
    EmailAuthProvider (..),
  )
where

import Wasp.Generator.AuthProviders.Common (ProviderId, fromProviderId)

data EmailAuthProvider = EmailAuthProvider
  { -- Unique identifier of the auth provider
    providerId :: ProviderId,
    -- Used for pretty printing
    displayName :: String
  }

serverLoginUrl :: EmailAuthProvider -> String
serverLoginUrl provider = "/auth/" ++ fromProviderId provider.providerId ++ "/login"

serverSignupUrl :: EmailAuthProvider -> String
serverSignupUrl provider = "/auth/" ++ fromProviderId provider.providerId ++ "/signup"

serverRequestPasswordResetUrl :: EmailAuthProvider -> String
serverRequestPasswordResetUrl provider = "/auth/" ++ fromProviderId provider.providerId ++ "/request-password-reset"

serverResetPasswordUrl :: EmailAuthProvider -> String
serverResetPasswordUrl provider = "/auth/" ++ fromProviderId provider.providerId ++ "/reset-password"

serverVerifyEmailUrl :: EmailAuthProvider -> String
serverVerifyEmailUrl provider = "/auth/" ++ fromProviderId provider.providerId ++ "/verify-email"
