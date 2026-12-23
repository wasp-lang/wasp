module Wasp.Generator.OptionalFeature
  ( getUsedOptionalFeaturesWithNpmDeps,
    allOptionalFeaturesNpmDeps,
  )
where

import Wasp.AppSpec (AppSpec)
import Wasp.ExternalConfig.Npm.PackageJson qualified as P
import Wasp.Generator.OptionalFeature.Common (OptionalFeature (..), getAllNpmDepsOfOptionalFeature)
import Wasp.Generator.SdkGenerator.EmailSender.Providers (emailSenderFeatures)
import Wasp.Generator.SdkGenerator.McpG (mcpFeature)
import Wasp.Generator.SdkGenerator.Server.AuthG (authFeature)
import Wasp.Generator.SdkGenerator.Server.JobGenerator (jobsFeature)
import Wasp.Generator.SdkGenerator.Server.OAuthG (socialAuthFeature)
import Wasp.Generator.WebSocket (webSocketsFeature)

{-
The optional `peerDependencies` of `@wasp/wasp#package.json` are the packages
that only optional features need, like `@sendgrid/mail` for the SendGrid email sender.

A user must list these deps in their own project's `package.json` once they use the feature,
because package managers don't install them automatically (validated by
'Wasp.Generator.Valid.PackageJson.Dependencies.optionalFeatureNpmDepsValidator').

`waspc` knows which feature needs which package through 'OptionalFeature',
and reads the versions from the project's installed `@wasp/wasp#package.json`.
-}

getUsedOptionalFeaturesWithNpmDeps :: AppSpec -> [OptionalFeature]
getUsedOptionalFeaturesWithNpmDeps spec = filter (\optionalFeature -> optionalFeature.isFeatureUsed spec) allOptionalFeaturesWithNpmDeps

allOptionalFeaturesNpmDeps :: [P.PackageName]
allOptionalFeaturesNpmDeps = concatMap getAllNpmDepsOfOptionalFeature allOptionalFeaturesWithNpmDeps

allOptionalFeatures :: [OptionalFeature]
allOptionalFeatures =
  [ authFeature,
    socialAuthFeature,
    jobsFeature,
    webSocketsFeature,
    mcpFeature
  ]
    ++ emailSenderFeatures

allOptionalFeaturesWithNpmDeps :: [OptionalFeature]
allOptionalFeaturesWithNpmDeps = filter hasNpmDeps allOptionalFeatures
  where
    hasNpmDeps = not . null . getAllNpmDepsOfOptionalFeature
