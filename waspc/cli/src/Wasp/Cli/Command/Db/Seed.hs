module Wasp.Cli.Command.Db.Seed
  ( seed,
    seedArgsParser,
  )
where

import qualified Control.Monad.Except as E
import Control.Monad.IO.Class (liftIO)
import Data.List (intercalate)
import Data.List.NonEmpty (NonEmpty ((:|)))
import qualified Data.List.NonEmpty as NE
import qualified Options.Applicative as Opt
import StrongPath ((</>))
import qualified Wasp.AppSpec as AS
import qualified Wasp.AppSpec.App as AS.App
import qualified Wasp.AppSpec.App.Db as AS.Db
import qualified Wasp.AppSpec.ExtImport as AS.ExtImport
import qualified Wasp.AppSpec.Valid as ASV
import Wasp.Cli.Command (Command, getConsole, require, singleProblemError)
import Wasp.Cli.Command.Db (makeDbCommand)
import Wasp.Cli.Command.Message (handOverTerminalC, runTaskC)
import Wasp.Cli.Command.Require.InWaspProject (InWaspProject (InWaspProject))
import Wasp.Cli.Command.Require.ValidNodeAndPackageManager (ValidNodeAndProjectPackageManager (ValidNodeAndProjectPackageManager))
import Wasp.Cli.Console (Console (..))
import qualified Wasp.Cli.Console.Prompter as Prompter
import Wasp.Cli.DevDb.ArgumentsParser (DevDbOptions, withDevDbOptions)
import Wasp.Cli.Util.Parser (ArgsParser (..), requirePrompter)
import Wasp.Generator.DbGenerator.Operations (dbSeed)
import qualified Wasp.Generator.ServerGenerator.RunConfig as ServerGenerator
import Wasp.Generator.Setup (SetupGoal (PrismaCliReady, SdkReady, UserCodeTypeChecked))
import Wasp.Project.Common (generatedAppDirInWaspProjectDir)
import Wasp.Util.TextStyle (styleLiteral)

-- | Seed functions import the SDK.--
-- Seeding type-checks the user's code with `tsc --build`, which doesn't notice
-- changes in the SDK (https://github.com/wasp-lang/wasp/issues/5516), so we also
-- need the user code type check.
seed :: (SeedArgs, DevDbOptions) -> Command ()
seed (SeedArgs {_seedName = maybeUserProvidedSeedName}, devDbOptions) = makeDbCommand devDbOptions [PrismaCliReady, SdkReady, UserCodeTypeChecked] $ \appSpec projectRunConfig -> do
  InWaspProject waspProjectDir <- require
  ValidNodeAndProjectPackageManager <- require
  let genProjectDir = waspProjectDir </> generatedAppDirInWaspProjectDir

  nameOfSeedToRun <- obtainNameOfExistingSeedToRun maybeUserProvidedSeedName appSpec

  console <- getConsole
  runTaskC ("Running the " <> styleLiteral nameOfSeedToRun <> " seed") ("Ran the " <> styleLiteral nameOfSeedToRun <> " seed") ("Failed to run the " <> styleLiteral nameOfSeedToRun <> " seed") . handOverTerminalC $
    liftIO (dbSeed console.writeRawOutput (ServerGenerator.makeEnvVars projectRunConfig) genProjectDir nameOfSeedToRun)
      >>= either (E.throwError . singleProblemError "Failed to seed the database") return

newtype SeedArgs = SeedArgs
  { _seedName :: Maybe String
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
            "There is no seed with the name "
              <> userProvidedSeedName
              <> "."
              <> ("\nValid seed names are: " <> intercalate ", " (NE.toList seedNames) <> ".")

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
getDbSeeds spec = AS.Db.seeds =<< AS.App.db (ASV.getApp spec)
