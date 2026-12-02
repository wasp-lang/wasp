module Test.Job.Util
  ( writeOutput,
  )
where

{- HLINT ignore "Avoid restricted function" -}

import qualified Data.Text.IO as T.IO
import System.IO (stderr)
import Wasp.Util.IO.Process (OutputStream (..), WriteOutput)

-- | Writes the jobs' output to the test's stdout and stderr.
writeOutput :: WriteOutput
writeOutput Stdout = T.IO.putStr
writeOutput Stderr = T.IO.hPutStr stderr
