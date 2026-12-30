module Wasp.Cli.Command.Db.Studio
  ( studio,
    StudioArgs (..),
    studioArgsParser,
  )
where

import Network.Socket (PortNumber)
import Options.Applicative qualified as Opt
import StrongPath ((</>))
import Wasp.Cli.Command (Command, getConsole, require)
import Wasp.Cli.Command.Db (makeDbCommand)
import Wasp.Cli.Command.Message (cliSendMessageC)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.Command.Require.ValidNodeAndPackageManager (ValidNodeAndProjectPackageManager (ValidNodeAndProjectPackageManager))
import Wasp.Cli.Console (Console (..))
import Wasp.Cli.DevDb.ArgumentsParser (DevDbOptions, withDevDbOptions)
import Wasp.Cli.Port (resolvePort)
import Wasp.Cli.Util.Parser (ArgsParser (..))
import Wasp.Cli.Util.PortArgument (portParser)
import Wasp.Generator.DbGenerator.Jobs (runStudio)
import Wasp.Generator.ServerGenerator.RunConfig qualified as ServerGenerator
import Wasp.Generator.Setup (SetupGoal (PrismaCliReady))
import Wasp.Job qualified as Job
import Wasp.Message qualified as Msg
import Wasp.Project.Common (generatedAppDirInWaspProjectDir)
import Wasp.Util.TextStyle (styleLiteral)

newtype StudioArgs = StudioArgs
  { port :: Maybe PortNumber
  }

studioArgsParser :: ArgsParser (StudioArgs, DevDbOptions)
studioArgsParser =
  withDevDbOptions
    $ ArgsParser "wasp db studio"
    $ StudioArgs
      <$> Opt.optional (portParser "port" ("Port to run the database studio on (default: " ++ show defaultPrismaStudioPort ++ ")"))

studio :: (StudioArgs, DevDbOptions) -> Command ()
studio (args, devDbOptions) = makeDbCommand devDbOptions [PrismaCliReady] $ \_appSpec projectRunConfig -> do
  InWaspProject waspProjectDir <- require
  ValidNodeAndProjectPackageManager <- require
  let genProjectDir = waspProjectDir </> generatedAppDirInWaspProjectDir

  studioPort <-
    resolvePort
      args.port
      defaultPrismaStudioPort
      []
      ("Choose a different port with " ++ styleLiteral "--port" ++ ", or free up this one.")
      ("Free at least one of those ports by exiting the program listening on it, or choose the port yourself with " ++ styleLiteral "--port" ++ ".")

  cliSendMessageC $ Msg.Info "Starting Prisma Studio..."

  console <- getConsole
  _ <-
    Job.run console.writeRawOutput
      $ Job.prefixWith Job.Db
      $ runStudio (ServerGenerator.makeEnvVars projectRunConfig) genProjectDir studioPort

  error "This should never happen, studio should never stop."

-- | The port Prisma Studio uses when it isn't given one.
defaultPrismaStudioPort :: PortNumber
defaultPrismaStudioPort = 5555
