module Node.PackageManager.DetectionTest where

import Control.Exception (bracket)
import Control.Monad ((>=>))
import Data.List (isInfixOf)
import Data.Maybe (fromJust)
import StrongPath (relfile, (</>))
import qualified StrongPath as SP
import System.Directory (canonicalizePath)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import qualified Wasp.Node.PackageManager as PM
import Wasp.Node.PackageManager.Detection.UserAgent (userAgentEnvVarName)
import Wasp.Project.Common (WaspProjectDir)

spec_Node_PackageManager_Detection :: Spec
spec_Node_PackageManager_Detection = do
  -- One test, because tests run in parallel and the user agent is an
  -- environment variable.
  it "prefers the project files over the user agent, defaults to npm, and fails on an unsupported user agent" $ do
    withUserAgent (Just "npm/10.9.0 node/v22.11.0 darwin arm64 workspaces/false") $ do
      PM.detectInvokingPackageManager `shouldReturn` Right PM.npmPackageManager

      withWaspProject $ \waspProjectDir ->
        PM.detectProjectPackageManager waspProjectDir `shouldReturn` Right PM.npmPackageManager

    withUserAgent (Just "bun/1.1.38 npm/? node/v22.6.0 darwin arm64") $ do
      PM.detectInvokingPackageManager >>= shouldFailMentioning ["bun"]

      withWaspProject $
        PM.detectProjectPackageManager >=> shouldFailMentioning ["bun"]

      withWaspProject $ \waspProjectDir -> do
        _ <- writeEmptyFile waspProjectDir [relfile|package-lock.json|]
        PM.detectProjectPackageManager waspProjectDir `shouldReturn` Right PM.npmPackageManager

    withUserAgent Nothing $ do
      PM.detectInvokingPackageManager `shouldReturn` Right PM.npmPackageManager

      withWaspProject $ \waspProjectDir ->
        PM.detectProjectPackageManager waspProjectDir `shouldReturn` Right PM.npmPackageManager

  -- This never gets to the user agent, so it can run next to the previous test.
  it "fails when Wasp doesn't support the project's package manager" $
    withWaspProject $ \waspProjectDir -> do
      lockfile <- writeEmptyFile waspProjectDir [relfile|pnpm-lock.yaml|]
      PM.detectProjectPackageManager waspProjectDir
        >>= shouldFailMentioning ["pnpm", SP.fromAbsFile lockfile]

  it "falls back to the default when Wasp doesn't support the project's package manager" $
    withWaspProject $ \waspProjectDir -> do
      _ <- writeEmptyFile waspProjectDir [relfile|pnpm-lock.yaml|]
      PM.detectProjectPackageManagerOrDefault waspProjectDir `shouldReturn` PM.defaultPackageManager
  where
    withUserAgent maybeUserAgent action =
      bracket
        (lookupEnv userAgentEnvVarName <* setUserAgent maybeUserAgent)
        setUserAgent
        (const action)

    setUserAgent = maybe (unsetEnv userAgentEnvVarName) (setEnv userAgentEnvVarName)

    withWaspProject check =
      withSystemTempDirectory "wasp-package-manager" $ \tempDir -> do
        waspProjectDir <- fromJust . SP.parseAbsDir <$> canonicalizePath tempDir
        -- The @.git@ keeps detection out of the parent directories of the temporary one.
        _ <- writeEmptyFile waspProjectDir [relfile|.git|]
        check (waspProjectDir :: SP.Path' SP.Abs (SP.Dir WaspProjectDir))

    writeEmptyFile dir file = do
      let absFile = dir </> file
      writeFile (SP.fromAbsFile absFile) ""
      return (absFile :: SP.Path' SP.Abs SP.File')

    shouldFailMentioning mentions = \case
      Right packageManager -> expectationFailure $ "Expected a failure, but got " ++ show packageManager
      Left unsupportedPackageManager ->
        PM.getUnsupportedPackageManagerErrorMessage unsupportedPackageManager
          `shouldSatisfy` (\message -> all (`isInfixOf` message) mentions)
