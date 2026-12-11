module Wasp.Cli.Util.Parser
  ( ArgsParser (..),
    withArguments,
    withNoArguments,
    getParserHelpMessage,
    requirePrompter,
  )
where

import Control.Applicative ((<**>))
import Control.Monad.Except (throwError)
import qualified Options.Applicative as Opt
import qualified System.Exit as EC
import Wasp.Cli.Command (Command, CommandError (CommandError), getConsole)
import Wasp.Cli.Command.Call (Arguments)
import Wasp.Cli.Command.Message (cliSendMessageC)
import Wasp.Cli.Console (Console (..))
import Wasp.Cli.Console.Prompter (Prompter)
import qualified Wasp.Message as Msg

data ArgsParser a = ArgsParser
  { commandName :: String,
    optParser :: Opt.Parser a
  }

withArguments :: ArgsParser a -> (a -> Command ()) -> Arguments -> Command ()
withArguments argsParser onSuccess args =
  case parseArguments argsParser args of
    (ArgsParsed result) -> onSuccess result
    (ParseFailure helpMessage) -> throwError $ CommandError "Parsing arguments failed" helpMessage
    (ShowHelp helpMessage) -> cliSendMessageC $ Msg.Info helpMessage

-- | For a command that takes no arguments, so that it still answers `--help`
-- and rejects anything else it is given.
withNoArguments :: String -> Command () -> Arguments -> Command ()
withNoArguments commandName command = withArguments noArgsParser (const command)
  where
    noArgsParser = ArgsParser commandName $ pure ()

getParserHelpMessage :: ArgsParser a -> String
getParserHelpMessage argsParser =
  case parseArguments argsParser [helpFlag] of
    ShowHelp helpMessage -> helpMessage
    _unexpected -> error $ "Asking '" <> commandName argsParser <> "' for " <> helpFlag <> " didn't produce help, but this should never happen"
  where
    -- Must match the flag 'Opt.helper' defines.
    helpFlag = "--help"

-- | Call this before prompting the user.
-- If stdin is not an interactive terminal, the command fails with its full
-- usage, showing how to call it non-interactively.
requirePrompter :: ArgsParser a -> Command Prompter
requirePrompter argsParser = do
  console <- getConsole
  case console.prompter of
    Just prompter -> return prompter
    Nothing ->
      throwError
        $ CommandError "Interactive terminal required"
        $ "Wasp needs to ask you something, but stdin is not an interactive terminal.\n"
          <> "Either run this command from a terminal, or pass everything it needs as arguments:\n\n"
          <> getParserHelpMessage argsParser

data ArgsParseResult args
  = ArgsParsed args
  | ParseFailure String
  | ShowHelp String

parseArguments :: ArgsParser a -> Arguments -> ArgsParseResult a
parseArguments ArgsParser {commandName = cmdName, optParser = optParser'} args =
  case Opt.execParserPure parserPreferences parserInfo args of
    (Opt.Success success) -> ArgsParsed success
    (Opt.CompletionInvoked _) ->
      error $ "Completion invoked when parsing '" <> cmdName <> "', but this should never happen"
    (Opt.Failure failure) ->
      case Opt.execFailure failure cmdName of
        (help, EC.ExitSuccess, _) -> ShowHelp $ show help
        (help, EC.ExitFailure _, _) -> ParseFailure $ show help
  where
    parserInfo = Opt.info (optParser' <**> Opt.helper) Opt.fullDesc

parserPreferences :: Opt.ParserPrefs
parserPreferences = Opt.defaultPrefs
