module Wasp.Generator.TypeAugmentationGenerator.App.Sdk.JsImport
  ( extOperationImportToImportJson,
    extImportToImportJson,
  )
where

import Data.Aeson qualified as Aeson
import Data.Maybe (fromJust)
import StrongPath (Dir, Path, Posix, Rel, relDirToPosix, (</>))
import StrongPath qualified as SP
import Wasp.AppSpec.ExtImport qualified as EI
import Wasp.Generator.Common (dropExtensionFromImportPath)
import Wasp.Generator.JsImport (getAliasedExtImportIdentifier)
import Wasp.Generator.JsImport qualified as GJI
import Wasp.Generator.TypeAugmentationGenerator.App.Sdk.Common (SdkTypeAugmentationRootDir, sdkTypeAugmentationRootDirInGeneratedCodeDir)
import Wasp.JsImport (JsImport (..), JsImportKind (TypeImport), JsImportPath (..))
import Wasp.Project.Common (UserSrcDir, srcDirInWaspProjectDir, waspProjectDirFromGeneratedAppDir)
import Wasp.Util.StrongPath (invertRelDir)

extImportToImportJson :: Maybe EI.ExtImport -> Aeson.Value
extImportToImportJson maybeExtImport = GJI.jsImportToImportJson jsImport
  where
    jsImport = extImportToJsImport <$> maybeExtImport

extOperationImportToImportJson :: EI.ExtImport -> Aeson.Value
extOperationImportToImportJson =
  GJI.jsImportToImportJson
    . Just
    . extImportToJsImport

extImportToJsImport :: EI.ExtImport -> JsImport
extImportToJsImport extImport@(EI.ExtImport extImportName extImportPath _) =
  JsImport
    { kind = TypeImport,
      path = RelativeImportPath importPath,
      name = GJI.extImportNameToJsImportName extImportName,
      importAlias = Just $ getAliasedExtImportIdentifier extImport
    }
  where
    importPath = dropExtensionFromImportPath $ SP.castRel $ extSrcDirFromSdkTypesRootDir </> extImportPath

extSrcDirFromSdkTypesRootDir :: Path Posix (Rel SdkTypeAugmentationRootDir) (Dir UserSrcDir)
extSrcDirFromSdkTypesRootDir =
  SP.castRel
    $ fromJust
    $ relDirToPosix
    $ generatedCodeDirFromTypesRootDir </> waspProjectDirFromGeneratedAppDir </> srcDirInWaspProjectDir
  where
    generatedCodeDirFromTypesRootDir = invertRelDir sdkTypeAugmentationRootDirInGeneratedCodeDir
