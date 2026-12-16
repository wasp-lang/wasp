module Wasp.Cli.Console.Internal.TerminalPrompter
  ( makeTerminalPrompter,
  )
where

import Control.Applicative ((<|>))
import Data.Char (toLower)
import Data.Foldable (find)
import Data.Function ((&))
import Data.List (intercalate)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Text.Read (readMaybe)
import Wasp.Cli.Console.Internal.OutputStyle (OutputStyle, renderInOutputStyle)
import Wasp.Cli.Console.Prompter (IsOption (..), Prompter (Prompter))
import Wasp.Cli.Console.Prompter qualified as Prompter
import Wasp.Cli.Shell (InteractiveTerminal, getShell, putStrFlush, readLine)
import Wasp.Util.TextStyle qualified as TextStyle

makeTerminalPrompter :: OutputStyle -> InteractiveTerminal -> Prompter
makeTerminalPrompter outputStyle interactiveTerminal =
  Prompter
    { Prompter.askForInput = askForInput terminal,
      Prompter.askForRequiredInput = askForRequiredInput terminal,
      Prompter.askForConfirmation = askForConfirmation terminal,
      Prompter.askToChoose = askToChoose terminal
    }
  where
    terminal = PrompterTerminal {interactiveTerminal, outputStyle}

data PrompterTerminal = PrompterTerminal
  { interactiveTerminal :: InteractiveTerminal,
    outputStyle :: OutputStyle
  }

askForRequiredInput :: PrompterTerminal -> String -> IO String
askForRequiredInput terminal question = repeatIfNull terminal $ askForInput terminal question

-- | Asks a yes/no question. Only "y" or "yes" (case-insensitive) count as yes.
askForConfirmation :: PrompterTerminal -> String -> IO Bool
askForConfirmation terminal question = do
  answer <- askForInput terminal (question <> " [y/N]")
  return $ map toLower answer `elem` ["y", "yes"]

askToChoose :: forall o. (IsOption o) => PrompterTerminal -> String -> NonEmpty o -> IO o
askToChoose _ _ (singleOption :| []) = return singleOption
askToChoose terminal question options = do
  putPromptLine terminal $ TextStyle.applyStyles [TextStyle.Bold] question
  putPromptLine terminal showIndexedOptions
  answer <- prompt terminal
  getOptionMatchingAnswer answer & maybe printErrorAndAskAgain return
  where
    getOptionMatchingAnswer :: String -> Maybe o
    getOptionMatchingAnswer "" = Just defaultOption
    getOptionMatchingAnswer answer =
      getOptionByIndex answer <|> getOptionByName answer

    getOptionByIndex :: String -> Maybe o
    getOptionByIndex idxStr =
      case readMaybe idxStr of
        Just idx | idx >= 1 && idx <= length options -> Just $ options NE.!! (idx - 1)
        _invalidIndex -> Nothing

    getOptionByName :: String -> Maybe o
    getOptionByName name = find ((== name) . showOption) options

    printErrorAndAskAgain :: IO o
    printErrorAndAskAgain = do
      putPromptLine terminal $ TextStyle.applyStyles [TextStyle.Red] "Invalid selection. Type the name or the index of the option."
      askToChoose terminal question options

    showIndexedOptions :: String
    showIndexedOptions = intercalate "\n" $ showIndexedOption <$> zip [1 ..] (NE.toList options)
      where
        showIndexedOption (idx, option) =
          concat
            [ indexPrefix,
              optionName,
              tags,
              optionDescription
            ]
          where
            indexPrefix = TextStyle.applyStyles [TextStyle.Yellow] (showIndex idx) <> " "
            optionName = TextStyle.applyStyles [TextStyle.Bold] (showOption option)
            tags = whenDefault (TextStyle.applyStyles [TextStyle.Yellow] " (default)")
            optionDescription = showDescription (idx, option)
            whenDefault xs = if isDefaultOption option then xs else mempty

        showIndex idx = "[" ++ show (idx :: Int) ++ "]"

        showDescription (idx, option) = case showOptionDescription option of
          Just description -> "\n" <> replicate indentLength ' ' <> description
          Nothing -> ""
          where
            indentLength = length (showIndex idx) + 1

    defaultOption :: o
    defaultOption = NE.head options

    isDefaultOption :: o -> Bool
    isDefaultOption option = showOption option == showOption defaultOption

askForInput :: PrompterTerminal -> String -> IO String
askForInput terminal question = do
  putPromptText terminal $ TextStyle.applyStyles [TextStyle.Bold] question
  prompt terminal

repeatIfNull :: (Foldable t) => PrompterTerminal -> IO (t a) -> IO (t a)
repeatIfNull terminal action = repeatUntil terminal null "This field cannot be empty." action

repeatUntil :: PrompterTerminal -> (a -> Bool) -> String -> IO a -> IO a
repeatUntil terminal predicate errorMessage action = do
  result <- action
  if predicate result
    then do
      putPromptLine terminal $ TextStyle.applyStyles [TextStyle.Red] errorMessage
      repeatUntil terminal predicate errorMessage action
    else return result

-- | Prompts for the user's answer and reads it.. Reaching the end of input
-- while waiting for an answer (Ctrl+D) throws 'PromptInputEnded'.
prompt :: PrompterTerminal -> IO String
prompt terminal = do
  let shell = getShell terminal.interactiveTerminal
  putPromptText terminal $ TextStyle.applyStyles [TextStyle.Yellow] " ▸ "
  T.unpack . T.strip . T.pack <$> readLine shell

putPromptLine :: PrompterTerminal -> String -> IO ()
putPromptLine terminal line = putPromptText terminal $ line <> "\n"

putPromptText :: PrompterTerminal -> String -> IO ()
putPromptText terminal = putStrFlush (getShell terminal.interactiveTerminal) . renderInOutputStyle terminal.outputStyle
