module Wasp.Generator.AuthProviders.UsernameAndPassword
  ( serverLoginUrl,
    serverSignupUrl,
    UsernameAndPasswordAuthProvider (..),
  )
where

import Wasp.Generator.AuthProviders.Common (ProviderId, fromProviderId)

data UsernameAndPasswordAuthProvider = UsernameAndPasswordAuthProvider
  { -- Unique identifier of the auth provider
    providerId :: ProviderId,
    -- Used for pretty printing
    displayName :: String
  }

serverLoginUrl :: UsernameAndPasswordAuthProvider -> String
serverLoginUrl provider = "/auth/" ++ fromProviderId provider.providerId ++ "/login"

serverSignupUrl :: UsernameAndPasswordAuthProvider -> String
serverSignupUrl provider = "/auth/" ++ fromProviderId provider.providerId ++ "/signup"
