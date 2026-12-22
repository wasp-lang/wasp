module Wasp.Generator.SdkGenerator.JsImport
  ( extImportToImportJson,
  )
where

import Data.Aeson qualified as Aeson
import Wasp.AppSpec.ExtImport qualified as EI
import Wasp.Generator.JsImport qualified as GJI
import Wasp.Generator.SdkGenerator.VirtualUserModules qualified as VUM
import Wasp.JsImport (JsImport (..), JsImportKind (ValueImport))

extImportToImportJson :: Maybe EI.ExtImport -> Aeson.Value
extImportToImportJson maybeExtImport = GJI.jsImportToImportJson jsImport
  where
    jsImport = extImportToJsImport <$> maybeExtImport

extImportToJsImport ::
  EI.ExtImport ->
  JsImport
extImportToJsImport extImport@(EI.ExtImport extImportName extImportPath _) =
  JsImport
    { kind = ValueImport,
      path = importPath,
      name = importName,
      importAlias = Just $ GJI.getAliasedExtImportIdentifier extImport
    }
  where
    importName = GJI.extImportNameToJsImportName extImportName
    importPath = VUM.extImportToVirtualUserModuleJsImportPath extImportPath
