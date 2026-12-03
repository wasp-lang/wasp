module Wasp.Project.Studio
  ( startStudio,
  )
where

import Control.Monad.Except (ExceptT (ExceptT), liftEither, runExceptT)
import Control.Monad.IO.Class (liftIO)
import Network.Socket (PortNumber)
import qualified System.Process as P
import Wasp.NodePackageFFI (RunnablePackage (WaspStudioPackage), getPackageProcessOptions)
import Wasp.Util (checkExitSuccess)

startStudio ::
  -- | Path to the data JSON file.
  FilePath ->
  -- | Port to run the studio on.
  PortNumber ->
  IO (Either String ())
startStudio pathToDataFile port = runExceptT $ do
  let startStudioArgs = ["--data-file", pathToDataFile, "--port", show port]

  cp <- ExceptT $ getPackageProcessOptions WaspStudioPackage startStudioArgs
  -- Set up the process so that it:
  -- - Inherits handles from the waspc process (it will print and read from stdin/out/err)
  -- - Delegates Ctrl+C: when waspc receives Ctrl+C while this process is running,
  --   it will properly shut-down the child process.
  --   See https://hackage.haskell.org/package/process-1.6.17.0/docs/System-Process.html#g:4.
  let cpInheritHandles =
        cp
          { P.std_in = P.Inherit,
            P.std_out = P.Inherit,
            P.std_err = P.Inherit,
            P.delegate_ctlc = True
          }
  exitCode <- liftIO $ P.withCreateProcess cpInheritHandles $ \_ _ _ ph -> P.waitForProcess ph
  liftEither $ checkExitSuccess "Studio command" exitCode
