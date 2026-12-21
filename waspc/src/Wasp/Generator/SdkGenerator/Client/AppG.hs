module Wasp.Generator.SdkGenerator.Client.AppG
  ( genClientApp,
  )
where

import Data.Aeson (object, (.=))
import Data.List (intercalate)
import StrongPath (relfile)
import StrongPath qualified as SP
import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App.Auth qualified as AS.Auth
import Wasp.AppSpec.Valid (getApp, isAuthEnabled)
import Wasp.Generator.AuthProviders.OAuth (clientOAuthCallbackPath, serverExchangeCodeForTokenUrl)
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.Monad (Generator)
import Wasp.Generator.SdkGenerator.Auth.Common (getOnAuthSucceededRedirectToOrDefault)
import Wasp.Generator.SdkGenerator.Common qualified as C
import Wasp.Generator.WebAppGenerator.Common qualified as WebApp
import Wasp.Generator.WebSocket qualified as WS
import Wasp.Util ((<++>))
import Wasp.Util.Js (makeJsStringLiteral)

genClientApp :: AppSpec -> Generator [FileDraft]
genClientApp spec =
  sequence
    [ genAppIndex spec,
      genWaspAppComponent spec
    ]
    <++> genLayout spec
    <++> genRouter spec
    <++> genAuthPages spec

genAppIndex :: AppSpec -> Generator FileDraft
genAppIndex spec =
  return $
    C.mkTmplFdWithData
      [relfile|client/app/index.tsx|]
      (object ["isAuthEnabled" .= isAuthEnabled spec])

genWaspAppComponent :: AppSpec -> Generator FileDraft
genWaspAppComponent spec =
  return $
    C.mkTmplFdWithData
      [relfile|client/app/components/WaspApp.tsx|]
      (object ["areWebSocketsUsed" .= WS.areWebSocketsUsed spec])

genRouter :: AppSpec -> Generator [FileDraft]
genRouter spec =
  sequence
    [ return $
        C.mkTmplFdWithData
          [relfile|client/app/router.tsx|]
          ( object
              [ "isExternalAuthEnabled" .= isExternalAuthEnabled,
                "oAuthCallbackPath" .= clientOAuthCallbackPath,
                "baseDir" .= SP.fromAbsDirP (WebApp.getBaseDir spec)
              ]
          )
    ]
  where
    maybeAuth = (getApp spec).auth
    isExternalAuthEnabled = maybe False AS.Auth.isExternalAuthEnabled maybeAuth

genAuthPages :: AppSpec -> Generator [FileDraft]
genAuthPages spec =
  case maybeAuth of
    Nothing -> return []
    Just auth ->
      sequence $
        genCreateAuthRequiredPage auth
          : [genOAuthCallbackPage auth | AS.Auth.isExternalAuthEnabled auth]
  where
    maybeAuth = (getApp spec).auth

genCreateAuthRequiredPage :: AS.Auth.Auth -> Generator FileDraft
genCreateAuthRequiredPage auth =
  return $
    C.mkTmplFdWithData
      [relfile|client/app/pages/createAuthRequiredPage.jsx|]
      (object ["onAuthFailedRedirectTo" .= makeJsStringLiteral auth.onAuthFailedRedirectTo])

genOAuthCallbackPage :: AS.Auth.Auth -> Generator FileDraft
genOAuthCallbackPage auth =
  return $
    C.mkTmplFdWithData
      [relfile|client/app/pages/OAuthCallback.tsx|]
      ( object
          [ "onAuthSucceededRedirectTo" .= makeJsStringLiteral (getOnAuthSucceededRedirectToOrDefault auth),
            "exchangeCodeForTokenUrl" .= serverExchangeCodeForTokenUrl
          ]
      )

genLayout :: AppSpec -> Generator [FileDraft]
genLayout spec =
  sequence
    [ genLayoutFile
    ]
  where
    genLayoutFile =
      return $
        C.mkTmplFdWithData
          [relfile|client/app/layout.tsx|]
          ( object
              [ "title" .= ((getApp spec).title :: String),
                "head" .= (maybe "" (intercalate "\n") (getApp spec).head :: String)
              ]
          )
