module Wasp.Generator.ServerGenerator.Auth.EmailAuthG
  ( genEmailAuth,
  )
where

import Data.Aeson (object, (.=))
import Data.Maybe (fromMaybe)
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
import qualified Wasp.AppSpec as AS
import qualified Wasp.AppSpec.App.Auth as AS.Auth
import qualified Wasp.AppSpec.App.Auth.EmailVerification as AS.Auth.EmailVerification
import qualified Wasp.AppSpec.App.Auth.PasswordReset as AS.Auth.PasswordReset
import qualified Wasp.AppSpec.App.EmailSender as AS.EmailSender
import Wasp.AppSpec.Util (getRoutePathFromRef)
import Wasp.Generator.AuthProviders (emailAuthProvider)
import Wasp.Generator.AuthProviders.Common (fromProviderId)
import qualified Wasp.Generator.AuthProviders.Email as Email
import Wasp.Generator.FileDraft (FileDraft)
import Wasp.Generator.Monad (Generator)
import qualified Wasp.Generator.ServerGenerator.Common as C
import Wasp.Generator.ServerGenerator.JsImport (extImportToImportJson)
import Wasp.Util ((<++>))
import Wasp.Util.Js (makeJsStringLiteral)

genEmailAuth :: AS.AppSpec -> AS.Auth.Auth -> Generator [FileDraft]
genEmailAuth spec auth = case emailAuth of
  Just emailAuthConfig ->
    sequence
      [ genEmailAuthConfig spec emailAuthConfig
      ]
      <++> genRoutes
  Nothing -> return []
  where
    emailAuth = auth.methods.email

genEmailAuthConfig :: AS.AppSpec -> AS.Auth.EmailAuthConfig -> Generator FileDraft
genEmailAuthConfig spec emailAuthConfig = return $ C.mkTmplFdWithDstAndData tmplFile dstFile (Just tmplData)
  where
    tmplFile = C.srcDirInServerTemplatesDir </> SP.castRel authIndexFileInSrcDir
    dstFile = C.serverSrcDirInServerRootDir </> authIndexFileInSrcDir

    tmplData =
      object
        [ "providerId" .= fromProviderId emailAuthProvider.providerId,
          "displayName" .= emailAuthProvider.displayName,
          "fromField" .= fromFieldJson,
          "emailVerificationClientRoute" .= makeJsStringLiteral emailVerificationClientRoute,
          "passwordResetClientRoute" .= makeJsStringLiteral passwordResetClientRoute,
          "getPasswordResetEmailContent" .= getPasswordResetEmailContent,
          "getVerificationEmailContent" .= getVerificationEmailContent,
          "userSignupFields" .= extImportToImportJson relPathToServerSrcDir maybeUserSignupFields,
          "isDevelopment" .= isDevelopment
        ]

    fromFieldJson =
      object
        [ "name" .= makeJsStringLiteral (fromMaybe "" maybeName),
          "email" .= makeJsStringLiteral email
        ]

    fromField = emailAuthConfig.fromField
    maybeName = fromField.name
    email = fromField.email

    isDevelopment = AS.isDevelopment spec

    emailVerificationClientRoute = getRoutePathFromRef spec emailVerification.clientRoute
    passwordResetClientRoute = getRoutePathFromRef spec passwordReset.clientRoute
    getPasswordResetEmailContent = extImportToImportJson relPathToServerSrcDir passwordReset.getEmailContentFn
    getVerificationEmailContent = extImportToImportJson relPathToServerSrcDir emailVerification.getEmailContentFn
    maybeUserSignupFields = emailAuthConfig.userSignupFields

    emailVerification = emailAuthConfig.emailVerification
    passwordReset = emailAuthConfig.passwordReset

    relPathToServerSrcDir :: Path Posix (Rel importLocation) (Dir C.ServerSrcDir)
    relPathToServerSrcDir = [reldirP|../../../|]

    authIndexFileInSrcDir :: Path' (Rel C.ServerSrcDir) File'
    authIndexFileInSrcDir = [relfile|auth/providers/config/email.ts|]

genRoutes :: Generator [FileDraft]
genRoutes =
  sequence
    [ genFileCopy [relfile|auth/providers/email/signup.ts|],
      genFileCopy [relfile|auth/providers/email/login.ts|],
      genFileCopy [relfile|auth/providers/email/resetPassword.ts|],
      genFileCopy [relfile|auth/providers/email/requestPasswordReset.ts|],
      genFileCopy [relfile|auth/providers/email/verifyEmail.ts|]
    ]
  where
    genFileCopy = return . C.mkSrcTmplFd
