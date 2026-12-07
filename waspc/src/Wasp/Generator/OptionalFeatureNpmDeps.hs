module Wasp.Generator.OptionalFeatureNpmDeps
  ( getUsedOptionalFeaturesWithNpmDeps,
    getNpmDepsOfUsedOptionalFeatures,
    allOptionalFeaturesNpmDeps,
  )
where

import Wasp.AppSpec (AppSpec)
import qualified Wasp.ExternalConfig.Npm.PackageJson as P
import Wasp.Generator.OptionalFeatureNpmDeps.Common (OptionalFeatureNpmDeps (..), getAllNpmDepsOfOptionalFeature)
import Wasp.Generator.SdkGenerator.EmailSender.Providers (emailSendersNpmDeps)
import Wasp.Generator.SdkGenerator.Server.AuthG (authNpmDeps)
import Wasp.Generator.SdkGenerator.Server.JobGenerator (jobsNpmDeps)
import Wasp.Generator.SdkGenerator.Server.OAuthG (socialAuthNpmDeps)
import Wasp.Generator.WebSocket (webSocketsNpmDeps)

getUsedOptionalFeaturesWithNpmDeps :: AppSpec -> [OptionalFeatureNpmDeps]
getUsedOptionalFeaturesWithNpmDeps spec = filter (`isFeatureUsed` spec) optionalFeaturesWithNpmDeps

getNpmDepsOfUsedOptionalFeatures :: AppSpec -> [P.PackageName]
getNpmDepsOfUsedOptionalFeatures = concatMap getAllNpmDepsOfOptionalFeature . getUsedOptionalFeaturesWithNpmDeps

-- | The optional peer dependencies of \@wasp/wasp. npm doesn't install them on
-- its own, so a project lists the ones its app's features need, and npm checks
-- their versions. A test checks that @packages/wasp/package.json@ lists all of
-- them, with their versions.
allOptionalFeaturesNpmDeps :: [P.PackageName]
allOptionalFeaturesNpmDeps = concatMap getAllNpmDepsOfOptionalFeature optionalFeaturesWithNpmDeps

optionalFeaturesWithNpmDeps :: [OptionalFeatureNpmDeps]
optionalFeaturesWithNpmDeps = filter hasNpmDeps allOptionalFeatures
  where
    hasNpmDeps = not . null . getAllNpmDepsOfOptionalFeature

allOptionalFeatures :: [OptionalFeatureNpmDeps]
allOptionalFeatures =
  [ authNpmDeps,
    socialAuthNpmDeps,
    jobsNpmDeps,
    webSocketsNpmDeps
  ]
    ++ emailSendersNpmDeps
