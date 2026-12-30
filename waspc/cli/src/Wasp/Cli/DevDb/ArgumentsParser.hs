module Wasp.Cli.DevDb.ArgumentsParser
  ( DevDbOptions (..),
    defaultDevDbOptions,
    devDbOptionsParser,
    withDevDbOptions,
  )
where

import Network.Socket (PortNumber)
import Options.Applicative qualified as Opt
import Wasp.Cli.Util.Parser
  ( ArgsParser (..),
    nonBlankReader,
  )
import Wasp.Cli.Util.PortArgument (portParser)
import Wasp.Db.Postgres (defaultPostgresDockerImageSpec, defaultPostgresPort)
import Wasp.Util.Docker (DockerImageName, DockerVolumeMountPath)

data DevDbOptions = DevDbOptions
  { dbPort :: Maybe PortNumber,
    dbImage :: DockerImageName,
    dbVolumeMountPath :: DockerVolumeMountPath
  }
  deriving (Eq, Show)

defaultDevDbOptions :: DevDbOptions
defaultDevDbOptions =
  DevDbOptions
    { dbPort = Nothing,
      dbImage = fst defaultPostgresDockerImageSpec,
      dbVolumeMountPath = snd defaultPostgresDockerImageSpec
    }

devDbOptionsParser :: Opt.Parser DevDbOptions
devDbOptionsParser =
  DevDbOptions
    <$> Opt.optional (portParser "db-port" ("Port to run the dev database on (default: " ++ show defaultPostgresPort ++ ")"))
    <*> Opt.option
      (nonBlankReader "the Docker image")
      ( Opt.long "db-image"
          <> Opt.metavar "IMAGE"
          <> Opt.help "Docker image to use for the database"
          <> Opt.showDefault
          <> Opt.value defaultDevDbOptions.dbImage
      )
    <*> Opt.option
      (nonBlankReader "the volume mount path")
      ( Opt.long "db-volume-mount-path"
          <> Opt.metavar "PATH"
          <> Opt.help "Path inside Docker container where database files are stored"
          <> Opt.showDefault
          <> Opt.value defaultDevDbOptions.dbVolumeMountPath
      )

withDevDbOptions :: ArgsParser a -> ArgsParser (a, DevDbOptions)
withDevDbOptions argsParser =
  argsParser {optParser = (,) <$> argsParser.optParser <*> devDbOptionsParser}
