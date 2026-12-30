module Wasp.Cli.Command.Db.Seed
  ( seed,
    seedArgsParser,
  )
where

import Control.Monad.Except qualified as E
import Control.Monad.IO.Class (liftIO)
import Data.List (intercalate)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.List.NonEmpty qualified as NE
import Options.Applicative qualified as Opt
import StrongPath ((</>))
import Wasp.AppSpec qualified as AS
import Wasp.AppSpec.App qualified as AS.App
import Wasp.AppSpec.App.Db qualified as AS.Db
import Wasp.AppSpec.ExtImport qualified as AS.ExtImport
import Wasp.AppSpec.Valid qualified as ASV
import Wasp.Cli.Command (Command, getConsole, require, singleProblemError)
import Wasp.Cli.Command.Db (makeDbCommand)
import Wasp.Cli.Command.Message (handOverTerminalC, runTaskC)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.Command.Require.ValidNodeAndPackageManager (ValidNodeAndProjectPackageManager (ValidNodeAndProjectPackageManager))
import Wasp.Cli.Console (Console (..))
import Wasp.Cli.Console.Prompter qualified as Prompter
import Wasp.Cli.DevDb.ArgumentsParser (DevDbOptions, withDevDbOptions)
import Wasp.Cli.Util.Parser (ArgsParser (..), requirePrompter)
import Wasp.Generator.DbGenerator.Operations (dbSeed)
import Wasp.Generator.ServerGenerator.RunConfig qualified as ServerGenerator
import Wasp.Generator.Setup (SetupGoal (PrismaCliReady, SdkReady, UserCodeTypeChecked))
import Wasp.Project.Common (generatedAppDirInWaspProjectDir)
import Wasp.Util (isBlank)
import Wasp.Util.TextStyle (styleLiteral, styleUserProvidedValue)

-- | Seed functions import the SDK.--
-- Seeding type-checks the user's code with `tsc --build`, which doesn't notice
-- changes in the SDK (https://github.com/wasp-lang/wasp/issues/5516), so we also
-- need the user code type check.
seed :: (SeedArgs, DevDbOptions) -> Command ()
seed (SeedArgs {seedName = maybeUserProvidedSeedName}, devDbOptions) = makeDbCommand devDbOptions [PrismaCliReady, SdkReady, UserCodeTypeChecked] $ \appSpec projectRunConfig -> do
  InWaspProject waspProjectDir <- require
  ValidNodeAndProjectPackageManager <- require
  let genProjectDir = waspProjectDir </> generatedAppDirInWaspProjectDir

  nameOfSeedToRun <- obtainNameOfExistingSeedToRun maybeUserProvidedSeedName appSpec

  console <- getConsole
  runTaskC ("Running the " <> styleUserProvidedValue nameOfSeedToRun <> " seed") . handOverTerminalC $
    liftIO (dbSeed console.writeRawOutput (ServerGenerator.makeEnvVars projectRunConfig) genProjectDir nameOfSeedToRun)
      >>= either (E.throwError . singleProblemError "Failed to seed the database") return

newtype SeedArgs = SeedArgs
  { seedName :: Maybe String
  }

seedArgsParser :: ArgsParser (SeedArgs, DevDbOptions)
seedArgsParser =
  withDevDbOptions
    $ ArgsParser "wasp db seed"
    $ SeedArgs
      <$> Opt.optional
        ( Opt.strArgument $
            Opt.metavar "SEED_NAME"
              <> Opt.help
                ( "Name of the seed to run. "
                    ++ "If multiple seeds are available and you don't pick one, Wasp will prompt you to pick interactively. "
                    ++ "Required when running non-interactively with more than one seed defined."
                )
        )

obtainNameOfExistingSeedToRun :: Maybe String -> AS.AppSpec -> Command String
obtainNameOfExistingSeedToRun maybeUserProvidedSeedName spec = do
  seedNames <- getSeedNames <$> getSeedsFromAppSpecOrThrowIfNone
  case maybeUserProvidedSeedName of
    Just name -> parseUserProvidedSeedName name seedNames
    Nothing -> case seedNames of
      seedName :| [] -> return seedName
      _seedNames -> do
        prompter <- requirePrompter seedArgsParser
        liftIO $ Prompter.askToChoose prompter "Choose a seed to run" seedNames
  where
    parseUserProvidedSeedName :: String -> NE.NonEmpty String -> Command String
    parseUserProvidedSeedName userProvidedSeedName seedNames =
      if userProvidedSeedName `elem` seedNames
        then return userProvidedSeedName
        else
          (E.throwError . singleProblemError "Invalid seed name") $
            whatIsWrongWithSeedName
              <> ("\nValid seed names are: " <> intercalate ", " (map styleUserProvidedValue $ NE.toList seedNames) <> ".")
      where
        whatIsWrongWithSeedName
          | isBlank userProvidedSeedName = "The seed name can't be empty."
          | otherwise = "There is no seed with the name " <> styleUserProvidedValue userProvidedSeedName <> "."

    getSeedsFromAppSpecOrThrowIfNone :: Command (NE.NonEmpty AS.ExtImport.ExtImport)
    getSeedsFromAppSpecOrThrowIfNone = case getDbSeeds spec of
      Just seeds@(_ : _) -> return $ NE.fromList seeds
      _noSeeds ->
        (E.throwError . singleProblemError "No seeds defined") $
          "You haven't defined any database seeding functions, so there is nothing to run.\n"
            <> "To do so, define seeding functions via "
            <> styleLiteral "app.db.seeds"
            <> " in your Wasp spec."

    getSeedNames :: (Functor f) => f AS.ExtImport.ExtImport -> f String
    getSeedNames seeds = AS.ExtImport.importIdentifier <$> seeds

getDbSeeds :: AS.AppSpec -> Maybe [AS.ExtImport.ExtImport]
getDbSeeds spec = AS.Db.seeds =<< (ASV.getApp spec).db
