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
import qualified Data.List.NonEmpty as NE
import qualified Data.Text as T
import Text.Read (readMaybe)
import Wasp.Cli.Console.Internal.Shell (InteractiveTerminal, getShell, putStrFlush, readLine)
import Wasp.Cli.Console.Prompter (IsOption (..), Prompter (Prompter))
import qualified Wasp.Cli.Console.Prompter as Prompter
import qualified Wasp.Util.TextStyle as TextStyle

makeTerminalPrompter :: InteractiveTerminal -> Prompter
makeTerminalPrompter interactiveTerminal =
  Prompter
    { Prompter.askForInput = askForInput interactiveTerminal,
      Prompter.askForRequiredInput = askForRequiredInput interactiveTerminal,
      Prompter.askForConfirmation = askForConfirmation interactiveTerminal,
      Prompter.askForConfirmationWithDefault = askForConfirmationWithDefault interactiveTerminal,
      Prompter.askToChoose = askToChoose interactiveTerminal
    }

askForRequiredInput :: InteractiveTerminal -> String -> IO String
askForRequiredInput terminal question = repeatIfNull terminal $ askForInput terminal question

-- | Asks a yes/no question. Only "y" or "yes" (case-insensitive) count as yes.
askForConfirmation :: InteractiveTerminal -> String -> IO Bool
askForConfirmation terminal = askForConfirmationWithDefault terminal False

-- | Asks a yes/no question. An empty answer gives the default. Otherwise only
-- the opposite of the default (case-insensitive "y"/"yes" or "n"/"no")
-- changes it.
askForConfirmationWithDefault :: InteractiveTerminal -> Bool -> String -> IO Bool
askForConfirmationWithDefault terminal defaultAnswer question = do
  answer <- map toLower <$> askForInput terminal (question <> answerHint)
  return $
    if defaultAnswer
      then answer `notElem` ["n", "no"]
      else answer `elem` ["y", "yes"]
  where
    answerHint = if defaultAnswer then " [Y/n]" else " [y/N]"

askToChoose :: forall o. (IsOption o) => InteractiveTerminal -> String -> NonEmpty o -> IO o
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

askForInput :: InteractiveTerminal -> String -> IO String
askForInput terminal question = do
  putStrFlush (getShell terminal) $ TextStyle.applyStyles [TextStyle.Bold] question
  prompt terminal

repeatIfNull :: (Foldable t) => InteractiveTerminal -> IO (t a) -> IO (t a)
repeatIfNull terminal action = repeatUntil terminal null "This field cannot be empty." action

repeatUntil :: InteractiveTerminal -> (a -> Bool) -> String -> IO a -> IO a
repeatUntil terminal predicate errorMessage action = do
  result <- action
  if predicate result
    then do
      putPromptLine terminal $ TextStyle.applyStyles [TextStyle.Red] errorMessage
      repeatUntil terminal predicate errorMessage action
    else return result

-- | Prompts for the user's answer and reads it.. Reaching the end of input
-- while waiting for an answer (Ctrl+D) throws an error 'isPromptInputEOF'
-- recognizes.
prompt :: InteractiveTerminal -> IO String
prompt terminal = do
  let shell = getShell terminal
  putStrFlush shell $ TextStyle.applyStyles [TextStyle.Yellow] " ▸ "
  T.unpack . T.strip . T.pack <$> readLine shell

putPromptLine :: InteractiveTerminal -> String -> IO ()
putPromptLine terminal line = putStrFlush (getShell terminal) $ line <> "\n"
