module Fixtures.Paths where

import Data.Maybe (fromJust)
import StrongPath qualified as SP
import System.FilePath qualified as FP

systemSPRoot :: SP.Path' SP.Abs (SP.Dir d)
systemSPRoot = fromJust $ SP.parseAbsDir systemFpRoot

systemFpRoot :: FilePath
systemFpRoot = if FP.pathSeparator == '\\' then "C:\\" else "/"
