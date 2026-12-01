module Test.Job.Util
  ( writeOutputToStdoutAndStderr,
  )
where

import qualified Data.Text.IO as T.IO
import System.IO (stderr)
import Wasp.Util.IO.Process (OutputStream (..), WriteOutput)

-- | Writes the jobs' output to the test's stdout and stderr.
writeOutputToStdoutAndStderr :: WriteOutput
writeOutputToStdoutAndStderr Stdout = T.IO.putStr
writeOutputToStdoutAndStderr Stderr = T.IO.hPutStr stderr
