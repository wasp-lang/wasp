module Tests.SdkPackageExportsTest (makeSdkPackageExportsTestTree) where

import Control.Monad (filterM, unless)
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as AesonKey
import Data.Aeson.KeyMap qualified as AesonKeyMap
import Data.ByteString qualified as BS
import Data.List (isInfixOf, isSuffixOf, stripPrefix)
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import FileSystem (SnapshotType (Current), getSnapshotsDir, snapshotDirInSnapshotsDir)
import StrongPath ((</>))
import StrongPath qualified as SP
import System.Directory (doesDirectoryExist, doesFileExist)
import System.FilePath qualified as FP
import Test.Hspec (Spec, expectationFailure, it)
import Test.Tasty (TestTree)
import Test.Tasty.Hspec (testSpec)

makeSdkPackageExportsTestTree :: IO TestTree
makeSdkPackageExportsTestTree =
  testSpec "SDK package exports" sdkPackageExportsSpec

sdkPackageExportsSpec :: Spec
sdkPackageExportsSpec = do
  it "points kitchen-sink SDK exports at generated source files" $ do
    sdkPackageDir <- getGeneratedKitchenSinkSdkPackageDir
    packageExports <- readPackageExports sdkPackageDir
    missingExportTargets <- filterM (fmap not . exportTargetExists sdkPackageDir) packageExports

    unless (null missingExportTargets)
      $ expectationFailure
      $ "Broken SDK package exports:\n"
        ++ unlines (map formatPackageExport missingExportTargets)

  -- TypeScript and the bundlers find a `wasp/*` import through one `paths`
  -- entry, `wasp/*` to `dist/*` of the generated SDK (see
  -- @packages/wasp/tsconfig.paths.json@). They never read the SDK's `exports`,
  -- so an export only works when its file is where that entry looks for it.
  it "exports only the files that the `wasp/*` import alias finds" $ do
    sdkPackageDir <- getGeneratedKitchenSinkSdkPackageDir
    packageExports <- readPackageExports sdkPackageDir
    let exportsOutOfReach = filter (not . isFoundThroughImportAlias) packageExports

    unless (null exportsOutOfReach)
      $ expectationFailure
      $ "SDK package exports that a `wasp/*` import can't reach:\n"
        ++ unlines (map formatPackageExport exportsOutOfReach)

data PackageExport = PackageExport
  { exportName :: String,
    exportTarget :: String
  }

getGeneratedKitchenSinkSdkPackageDir :: IO FilePath
getGeneratedKitchenSinkSdkPackageDir = do
  snapshotsDir <- getSnapshotsDir
  return $
    SP.fromAbsDir
      (snapshotsDir </> snapshotDirInSnapshotsDir "kitchen-sink" Current)
      FP.</> "wasp-app"
      FP.</> ".wasp"
      FP.</> "out"
      FP.</> "sdk"
      FP.</> "wasp"

readPackageExports :: FilePath -> IO [PackageExport]
readPackageExports sdkPackageDir = do
  packageJson <- BS.readFile $ sdkPackageDir FP.</> "package.json"
  case Aeson.eitherDecodeStrict packageJson of
    Left err -> fail $ "Failed to parse SDK package.json: " ++ err
    Right (Aeson.Object packageJsonObject) -> do
      case AesonKeyMap.lookup "exports" packageJsonObject of
        Just (Aeson.Object exportsObject) -> return $ collectStringExports $ AesonKeyMap.toList exportsObject
        Just _ -> fail "Expected SDK package.json#exports to be an object"
        Nothing -> fail "Expected SDK package.json to define exports"
    Right _ -> fail "Expected SDK package.json to be an object"

exportTargetExists :: FilePath -> PackageExport -> IO Bool
exportTargetExists sdkPackageDir PackageExport {exportTarget} =
  if "*" `isInfixOf` generatedSourcePath
    then doesDirectoryExist $ sdkPackageDir FP.</> wildcardParentDir generatedSourcePath
    else or <$> mapM (doesFileExist . (sdkPackageDir FP.</>)) (generatedSourcePathCandidates generatedSourcePath)
  where
    generatedSourcePath = exportTargetToGeneratedSourcePath exportTarget

-- | For `./client/app`, a file `dist/client/app.js` or an index file in
-- `dist/client/app/`.
isFoundThroughImportAlias :: PackageExport -> Bool
isFoundThroughImportAlias PackageExport {exportName, exportTarget} =
  exportTarget
    `elem` [ "./dist/" ++ dropPrefix "./" exportName ++ fileSuffix ++ extension
           | fileSuffix <- ["", "/index"],
             extension <- [".js", ".jsx"]
           ]

formatPackageExport :: PackageExport -> String
formatPackageExport PackageExport {exportName, exportTarget} = exportName ++ " -> " ++ exportTarget

collectStringExports :: [(AesonKey.Key, Aeson.Value)] -> [PackageExport]
collectStringExports = foldr go []
  where
    go (name, Aeson.String target) acc =
      PackageExport (AesonKey.toString name) (T.unpack target) : acc
    go _ acc = acc

exportTargetToGeneratedSourcePath :: String -> FilePath
exportTargetToGeneratedSourcePath = dropPrefix "dist/" . dropPrefix "./"

generatedSourcePathCandidates :: FilePath -> [FilePath]
generatedSourcePathCandidates target
  | ".jsx" `isSuffixOf` target = [target, replaceSuffix ".jsx" ".tsx" target]
  | ".js" `isSuffixOf` target = [target, replaceSuffix ".js" ".ts" target]
  | otherwise = [target]

wildcardParentDir :: FilePath -> FilePath
wildcardParentDir target = FP.dropTrailingPathSeparator $ takeWhile (/= '*') target

dropPrefix :: String -> String -> String
dropPrefix prefix value = fromMaybe value $ stripPrefix prefix value

replaceSuffix :: String -> String -> String -> String
replaceSuffix oldSuffix newSuffix value =
  take (length value - length oldSuffix) value ++ newSuffix
