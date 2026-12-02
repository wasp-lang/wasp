module Wasp.Generator.SdkGenerator.NodeCommands
  ( compileSdk,
  )
where

import Wasp.Generator.NodeCommand (NodeCommand (..))
import Wasp.Generator.SdkGenerator.Common (SdkRootDir)

compileSdk :: NodeCommand SdkRootDir
compileSdk = NodeCommand "tsc" []
