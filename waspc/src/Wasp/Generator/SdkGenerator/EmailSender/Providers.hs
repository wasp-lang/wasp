module Wasp.Generator.SdkGenerator.EmailSender.Providers
  ( EmailSenderProvider (..),
    getEmailSenderProvider,
    emailSenderFeatures,
  )
where

import StrongPath (File', Path', Rel, relfile)
import Wasp.AppSpec (AppSpec)
import qualified Wasp.AppSpec.App as AS.App
import qualified Wasp.AppSpec.App.EmailSender as AS.EmailSender
import Wasp.AppSpec.Valid (getApp)
import Wasp.Generator.OptionalFeature.Common (OptionalFeature (..))

data EmailSenderProvider = EmailSenderProvider
  { optionalFeature :: OptionalFeature,
    setupFnFile :: Path' (Rel ProvidersDir) File'
  }

data ProvidersDir

getEmailSenderProvider :: AS.EmailSender.EmailProvider -> EmailSenderProvider
getEmailSenderProvider = \case
  AS.EmailSender.SMTP -> smtp
  AS.EmailSender.SendGrid -> sendGrid
  AS.EmailSender.Mailgun -> mailgun
  AS.EmailSender.Resend -> resend
  AS.EmailSender.Dummy -> dummy

emailSenderFeatures :: [OptionalFeature]
emailSenderFeatures = map ((.optionalFeature) . getEmailSenderProvider) [minBound .. maxBound]

smtp :: EmailSenderProvider
smtp =
  EmailSenderProvider
    { optionalFeature =
        OptionalFeature
          { description = "the SMTP email sender",
            isFeatureUsed = isEmailProviderUsed AS.EmailSender.SMTP,
            dependencies = ["nodemailer"],
            devDependencies = ["@types/nodemailer"]
          },
      setupFnFile = [relfile|smtp.ts|]
    }

sendGrid :: EmailSenderProvider
sendGrid =
  EmailSenderProvider
    { optionalFeature =
        OptionalFeature
          { description = "the SendGrid email sender",
            isFeatureUsed = isEmailProviderUsed AS.EmailSender.SendGrid,
            dependencies = ["@sendgrid/mail"],
            devDependencies = []
          },
      setupFnFile = [relfile|sendgrid.ts|]
    }

mailgun :: EmailSenderProvider
mailgun =
  EmailSenderProvider
    { optionalFeature =
        OptionalFeature
          { description = "the Mailgun email sender",
            isFeatureUsed = isEmailProviderUsed AS.EmailSender.Mailgun,
            dependencies = ["mailgun.js"],
            devDependencies = []
          },
      setupFnFile = [relfile|mailgun.ts|]
    }

resend :: EmailSenderProvider
resend =
  EmailSenderProvider
    { optionalFeature =
        OptionalFeature
          { description = "the Resend email sender",
            isFeatureUsed = isEmailProviderUsed AS.EmailSender.Resend,
            dependencies = ["resend"],
            devDependencies = []
          },
      setupFnFile = [relfile|resend.ts|]
    }

dummy :: EmailSenderProvider
dummy =
  EmailSenderProvider
    { optionalFeature =
        OptionalFeature
          { description = "the Dummy email sender",
            isFeatureUsed = isEmailProviderUsed AS.EmailSender.Dummy,
            dependencies = [],
            devDependencies = []
          },
      setupFnFile = [relfile|dummy.ts|]
    }

isEmailProviderUsed :: AS.EmailSender.EmailProvider -> AppSpec -> Bool
isEmailProviderUsed emailProvider spec =
  ((.provider) <$> (getApp spec).emailSender) == Just emailProvider
