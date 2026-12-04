-- | The only module that writes Wasp's messages and the jobs' output to the
-- terminal. Only "Wasp.Cli.Console" and the modules next to this one use it,
-- to build what the console hands out to the rest of the code.
--
-- We eventually want to route all terminal communication through this module,
-- making it the only one allowed to work with stdout, stdin and stderr. See
-- https://github.com/wasp-lang/wasp/issues/5493 for details.
module Wasp.Cli.Console.Internal.Terminal
  ( Terminal,
    newTerminal,
    writeLine,
    writeRawOutput,
  )
where

import qualified Data.Text as T
import qualified Data.Text.IO as T.IO
import System.IO (Handle, hFlush, stderr, stdout)
import Wasp.Util.IO.Process (OutputStream (..))

-- | The terminal that Wasp runs in. There should only be a single one, created
-- at startup. It stands for the process's stdin, stdout and stderr.
data Terminal = Terminal

newTerminal :: IO Terminal
newTerminal = return Terminal

writeLine :: Terminal -> String -> IO ()
writeLine Terminal = putStrLn

writeRawOutput :: Terminal -> OutputStream -> T.Text -> IO ()
writeRawOutput Terminal outputStream output = T.IO.hPutStr outputHandle output >> hFlush outputHandle
  where
    outputHandle = getOutputStreamHandle outputStream

getOutputStreamHandle :: OutputStream -> Handle
getOutputStreamHandle Stdout = stdout
getOutputStreamHandle Stderr = stderr
