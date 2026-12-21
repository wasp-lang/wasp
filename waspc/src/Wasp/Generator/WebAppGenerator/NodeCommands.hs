module Wasp.Generator.WebAppGenerator.NodeCommands
  ( runDevServer,
  )
where

import Wasp.Generator.NodeCommand (NodeCommand (..))
import Wasp.Project.Common (WaspProjectDir)

runDevServer :: NodeCommand WaspProjectDir
runDevServer = NodeCommand "vite" []
