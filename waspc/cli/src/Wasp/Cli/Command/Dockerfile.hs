module Wasp.Cli.Command.Dockerfile
  ( printDockerfile,
  )
where

import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Text as T
import Wasp.Cli.Command (Command, getConsole, require, singleProblemError)
import Wasp.Cli.Command.Compile (defaultCompileOptions)
import Wasp.Cli.Command.Message (cliWriteDataC)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.Command.Require.WaspSpecAvailable (WaspSpecAvailable (WaspSpecAvailable))
import Wasp.Cli.Console (Console (..))
import Wasp.Problem (describeProblem)
import Wasp.Project (compileAndRenderDockerfile)

printDockerfile :: Command ()
printDockerfile = do
  InWaspProject waspProjectDir <- require
  WaspSpecAvailable <- require
  console <- getConsole
  dockerfileContentOrCompileErrors <- liftIO $ compileAndRenderDockerfile waspProjectDir (defaultCompileOptions console.reporter waspProjectDir)
  either
    (throwError . singleProblemError "Displaying Dockerfile failed due to a compilation error in your Wasp project" . unwords . map describeProblem)
    (cliWriteDataC . (++ "\n") . T.unpack)
    dockerfileContentOrCompileErrors
