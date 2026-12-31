module Wasp.Cli.Command.BashCompletion
  ( bashCompletion,
    printBashCompletionInstruction,
  )
where

import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Data.List (isPrefixOf)
import System.Environment qualified as ENV
import Wasp.Cli.Command (Command, singleProblemError)
import Wasp.Cli.Command.Message (cliWriteLineC)
import Wasp.Cli.Command.Show qualified as Command.Show
import Wasp.Cli.Command.Show.Subcommand qualified as Command.Show.Subcommand
import Wasp.Util.TextStyle (styleCode, styleLiteral)

-- generate bash completion depending on commands input
bashCompletion :: Command ()
bashCompletion = do
  -- COMP_LINE is exposed by the bash `complete` builtin (https://www.gnu.org/software/bash/manual/html_node/Bash-Variables.html)
  inputEntered <- liftIO (ENV.lookupEnv compLineEnvVarName) >>= maybe throwNoInputToCompleteError return
  -- COMP_LINE starts with the name of the program being completed (however the
  -- user invoked it, e.g. `wasp`, `wasp-cli`, or an custom alias), which we
  -- drop to get the arguments they entered.
  let inputArgs = drop 1 (words inputEntered)
  case inputArgs of
    [] -> listCommands commands
    ["db"] -> listCommands dbSubCommands
    ["show"] -> listCommands showSubCommands
    [cmdPrefix] -> listMatchingCommands cmdPrefix commands
    ["db", cmdPrefix] -> listMatchingCommands cmdPrefix dbSubCommands
    ["show", cmdPrefix] -> listMatchingCommands cmdPrefix showSubCommands
    _ -> cliWriteLineC ""
  where
    compLineEnvVarName = "COMP_LINE"
    throwNoInputToCompleteError =
      throwError
        $ singleProblemError "No input to complete"
        $ (styleCode "wasp completion:list" ++ " was called without the input it should complete (" ++ styleLiteral compLineEnvVarName ++ " isn't set).\n")
          ++ "This command isn't meant to be called directly. Your shell calls it to complete Wasp commands as you type.\n"
          ++ "To set up the completion, run "
          ++ styleCode "wasp completion"
          ++ "."
    commands =
      [ "new",
        "help",
        "version",
        "doctor",
        "completion",
        "uninstall",
        "dev",
        "db",
        "clean",
        "compile",
        "build",
        "deploy",
        "telemetry",
        "deps",
        "dockerfile",
        "show",
        "studio"
      ]
    dbSubCommands = ["start", "reset", "seed", "migrate-dev", "studio"]
    showSubCommands = Command.Show.Subcommand.name <$> Command.Show.subcommands
    listMatchingCommands :: String -> [String] -> Command ()
    listMatchingCommands cmdPrefix cmdList = listCommands $ filter (cmdPrefix `isPrefixOf`) cmdList
    listCommands :: [String] -> Command ()
    listCommands cmdList = cliWriteLineC $ unlines cmdList

printBashCompletionInstruction :: Command ()
printBashCompletionInstruction =
  cliWriteLineC $
    unlines
      [ "Setting up Bash auto-completion for Wasp:",
        "",
        "1. Add the following line at the end of your shell configuration file:",
        styleLiteral "     complete -o default -o nospace -C 'wasp completion:list' wasp",
        "",
        "   Default shell configuration file locations:",
        "   - Bash: " ++ styleLiteral "~/.bashrc",
        "   - Zsh: " ++ styleLiteral "~/.zshrc",
        "",
        "   Note for Zsh users: the " ++ styleLiteral "complete" ++ " builtin is provided by Bash, so you need",
        "   to enable Bash completion compatibility first by adding this line above it:",
        styleLiteral "     autoload -Uz +X bashcompinit && bashcompinit",
        "   Frameworks like Oh My Zsh enable this by default, so you can skip this step.",
        "",
        "2. Save the file and restart your terminal.",
        "",
        "Done! Now you can use the TAB key to auto-complete Wasp commands in your shell."
      ]
