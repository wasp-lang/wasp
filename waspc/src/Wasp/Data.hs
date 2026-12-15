module Wasp.Data
  ( DataDir,
    getAbsDataDirPath,
  )
where

import Paths_waspc qualified
import StrongPath (Abs, Dir, Path')
import StrongPath qualified as SP

data DataDir

getAbsDataDirPath :: IO (Path' Abs (Dir DataDir))
getAbsDataDirPath = Paths_waspc.getDataDir >>= SP.parseAbsDir
