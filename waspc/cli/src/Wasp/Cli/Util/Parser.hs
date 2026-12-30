module Wasp.Cli.Util.Parser
  ( ArgsParser (..),
    withArguments,
    getParserHelpMessage,
    requirePrompter,
    nonBlankReader,
    parseNonBlank,
  )
where

import Control.Applicative ((<**>))
import Control.Monad.Except (throwError)
import Options.Applicative qualified as Opt
import System.Exit qualified as EC
import Wasp.Cli.Command (Command, getConsole, singleProblemError)
import Wasp.Cli.Command.Call (Arguments)
import Wasp.Cli.Command.Message (cliWriteLineC)
import Wasp.Cli.Console (Console (..))
import Wasp.Cli.Console.Prompter (Prompter)
import Wasp.Util (isBlank)

data ArgsParser a = ArgsParser
  { commandName :: String,
    optParser :: Opt.Parser a
  }

withArguments :: ArgsParser a -> (a -> Command ()) -> Arguments -> Command ()
withArguments argsParser onSuccess args =
  case parseArguments argsParser args of
    (ArgsParsed result) -> onSuccess result
    (ParseFailure helpMessage) -> throwError $ singleProblemError "Parsing arguments failed" helpMessage
    (ShowHelp helpMessage) -> cliWriteLineC helpMessage

getParserHelpMessage :: ArgsParser a -> String
getParserHelpMessage argsParser =
  case parseArguments argsParser [helpFlag] of
    ShowHelp helpMessage -> helpMessage
    _unexpected -> error $ "Asking '" <> argsParser.commandName <> "' for " <> helpFlag <> " didn't produce help, but this should never happen"
  where
    -- Must match the flag 'Opt.helper' defines.
    helpFlag = "--help"

-- | Reads an argument that makes no sense when it is empty. It takes what the
-- argument is (e.g. "the migration name"), for the error.
nonBlankReader :: String -> Opt.ReadM String
nonBlankReader argumentDescription = Opt.eitherReader $ parseNonBlank argumentDescription

parseNonBlank :: String -> String -> Either String String
parseNonBlank argumentDescription input
  | isBlank input = Left $ argumentDescription ++ " can't be empty"
  | otherwise = Right input

-- | Call this before prompting the user.
-- If there is nobody to answer, the command fails with its full usage, showing
-- how to call it non-interactively.
requirePrompter :: ArgsParser a -> Command Prompter
requirePrompter argsParser = do
  console <- getConsole
  case console.prompter of
    Just prompter -> return prompter
    Nothing ->
      throwError
        $ singleProblemError "Interactive terminal required"
        $ "Wasp needs to ask you something, but it isn't running in an interactive terminal.\n"
          <> "Either run this command from a terminal, or pass everything it needs as arguments:\n\n"
          <> getParserHelpMessage argsParser

data ArgsParseResult args
  = ArgsParsed args
  | ParseFailure String
  | ShowHelp String

parseArguments :: ArgsParser a -> Arguments -> ArgsParseResult a
parseArguments ArgsParser {commandName, optParser} args =
  case Opt.execParserPure parserPreferences parserInfo args of
    (Opt.Success success) -> ArgsParsed success
    (Opt.CompletionInvoked _) ->
      error $ "Completion invoked when parsing '" <> commandName <> "', but this should never happen"
    (Opt.Failure failure) ->
      case Opt.execFailure failure commandName of
        (help, EC.ExitSuccess, _) -> ShowHelp $ show help
        (help, EC.ExitFailure _, _) -> ParseFailure $ show help
  where
    parserInfo = Opt.info (optParser <**> Opt.helper) Opt.fullDesc

parserPreferences :: Opt.ParserPrefs
parserPreferences = Opt.defaultPrefs
