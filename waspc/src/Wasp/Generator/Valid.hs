module Wasp.Generator.Valid (validateExternalConfigsWithAppSpec) where

import Wasp.AppSpec (AppSpec)
import Wasp.AppSpec qualified as AS
import Wasp.Generator.Monad (GeneratorError)
import Wasp.Generator.Valid.PackageJson (validatePackageJson)

validateExternalConfigsWithAppSpec :: AppSpec -> [GeneratorError]
validateExternalConfigsWithAppSpec spec =
  validatePackageJson spec spec.userPackageJson
