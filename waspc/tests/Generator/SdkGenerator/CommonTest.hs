module Generator.SdkGenerator.CommonTest where

import Data.Aeson ((.:))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson.Types
import Data.List (stripPrefix)
import Data.Map qualified as M
import Data.Maybe (fromMaybe)
import Data.Text.Encoding qualified as TE
import StrongPath ((</>))
import Test.Hspec
import Wasp.Generator.SdkGenerator.Common
  ( sdkPackageJsonInSdkTemplatesDir,
    sdkPackageJsonTmplData,
    sdkTemplatesDirInTemplatesDir,
  )
import Wasp.Generator.Templates (compileAndRenderTemplate)

-- | TypeScript and the bundlers find a `wasp/*` import through one `paths`
-- entry, `wasp/*` to `dist/*` of the generated SDK (see
-- @packages/wasp/tsconfig.paths.json@). They never read the SDK's `exports`,
-- so an export only works when its file is where that entry looks for it.
spec_sdkPackageJsonExports :: Spec
spec_sdkPackageJsonExports = do
  describe "the `exports` of the SDK's package.json" $ do
    it "each point at the file that the `wasp/*` entry in `paths` finds" $ do
      sdkExports <- readSdkExports
      M.filterWithKey (\exportSubpath file -> file `notElem` filesFoundThroughPaths exportSubpath) sdkExports
        `shouldBe` M.empty

  describe "packages/wasp/tsconfig.paths.json" $ do
    it "maps the `wasp/*` imports to the `dist` dir of the generated SDK" $ do
      paths <- readPaths "../packages/wasp/tsconfig.paths.json"
      M.lookup "wasp/*" paths `shouldBe` Just ["${configDir}/.wasp/out/sdk/wasp/dist/*"]

    it "maps the Wasp Spec imports to the types that the package re-exports" $ do
      paths <- readPaths "../packages/wasp/tsconfig.paths.json"
      M.delete "wasp/*" paths
        `shouldBe` M.fromList
          [ ("wasp/spec", ["./lib/spec.d.ts"]),
            ("wasp/spec/internal", ["./lib/spec-internal.d.ts"])
          ]
  where
    -- For `./client/app`, a file `dist/client/app.js` or an index file in
    -- `dist/client/app/`.
    filesFoundThroughPaths :: String -> [FilePath]
    filesFoundThroughPaths exportSubpath =
      [ "./dist/" ++ pathInSdk ++ suffix ++ extension
      | suffix <- ["", "/index"],
        extension <- [".js", ".jsx"]
      ]
      where
        pathInSdk = fromMaybe exportSubpath $ stripPrefix "./" exportSubpath

    -- The SDK's package.json template is the only place that lists its exports.
    readSdkExports :: IO (M.Map String FilePath)
    readSdkExports = do
      packageJsonText <-
        compileAndRenderTemplate
          (sdkTemplatesDirInTemplatesDir </> sdkPackageJsonInSdkTemplatesDir)
          sdkPackageJsonTmplData
      either (error . ("The SDK's package.json template has no valid `exports`: " ++)) return $
        Aeson.eitherDecodeStrict (TE.encodeUtf8 packageJsonText)
          >>= Aeson.Types.parseEither (Aeson.withObject "package.json" (.: "exports"))

    -- Tests run with waspc/ as the working directory.
    readPaths :: FilePath -> IO (M.Map String [FilePath])
    readPaths tsConfigFile =
      either (error . ((tsConfigFile ++ ": ") ++)) return . (>>= parsePaths)
        =<< Aeson.eitherDecodeFileStrict' tsConfigFile
      where
        parsePaths = Aeson.Types.parseEither $ Aeson.withObject "tsconfig" $ \tsConfig ->
          tsConfig .: "compilerOptions" >>= (.: "paths")
