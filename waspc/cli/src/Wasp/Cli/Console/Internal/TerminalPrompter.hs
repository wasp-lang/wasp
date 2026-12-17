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
import Wasp.Cli.Console.Internal.StyledOutput (writeStyled, writeStyledLine)
import Wasp.Cli.Console.Prompter (IsOption (..), Prompter (Prompter))
import Wasp.Cli.Console.Prompter qualified as Prompter
import Wasp.Cli.Shell (InteractiveTerminal, Shell, getPromptStream, getShell, readLine)
import Wasp.Util.IO.Process (OutputStream)
import Wasp.Util.TextStyle qualified as TextStyle

makeTerminalPrompter :: InteractiveTerminal -> Prompter
makeTerminalPrompter interactiveTerminal =
  Prompter
    { Prompter.askForInput = askForInput interactiveTerminal,
      Prompter.askForRequiredInput = askForRequiredInput interactiveTerminal,
      Prompter.askForConfirmation = askForConfirmation interactiveTerminal,
      Prompter.askToChoose = askToChoose interactiveTerminal
    }

askForRequiredInput :: InteractiveTerminal -> String -> IO String
askForRequiredInput terminal question =
  repeatIfNull (getShell terminal) (getPromptStream terminal) $ askForInput terminal question

-- | Asks a yes/no question. Only "y" or "yes" (case-insensitive) count as yes.
askForConfirmation :: InteractiveTerminal -> String -> IO Bool
askForConfirmation terminal question = do
  answer <- askForInput terminal (question <> " [y/N]")
  return $ map toLower answer `elem` ["y", "yes"]

askToChoose :: forall o. (IsOption o) => InteractiveTerminal -> String -> NonEmpty o -> IO o
askToChoose _ _ (singleOption :| []) = return singleOption
askToChoose terminal question options = do
  writeStyledLine shell promptStream $ TextStyle.applyStyles [TextStyle.Bold] question
  writeStyledLine shell promptStream showIndexedOptions
  answer <- prompt terminal
  getOptionMatchingAnswer answer & maybe printErrorAndAskAgain return
  where
    shell = getShell terminal
    promptStream = getPromptStream terminal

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
      writeStyledLine shell promptStream $ TextStyle.applyStyles [TextStyle.Red] "Invalid selection. Type the name or the index of the option."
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
  writeStyled (getShell terminal) (getPromptStream terminal) . T.pack $ TextStyle.applyStyles [TextStyle.Bold] question
  prompt terminal

repeatIfNull :: (Foldable t) => Shell -> OutputStream -> IO (t a) -> IO (t a)
repeatIfNull shell outputStream action = repeatUntil shell outputStream null "This field cannot be empty." action

repeatUntil :: Shell -> OutputStream -> (a -> Bool) -> String -> IO a -> IO a
repeatUntil shell outputStream predicate errorMessage action = do
  result <- action
  if predicate result
    then do
      writeStyledLine shell outputStream $ TextStyle.applyStyles [TextStyle.Red] errorMessage
      repeatUntil shell outputStream predicate errorMessage action
    else return result

-- | Prompts for the user's answer and reads it.. Reaching the end of input
-- while waiting for an answer (Ctrl+D) throws 'PromptInputEnded'.
prompt :: InteractiveTerminal -> IO String
prompt terminal = do
  writeStyled (getShell terminal) (getPromptStream terminal) . T.pack $ TextStyle.applyStyles [TextStyle.Yellow] " ▸ "
  T.unpack . T.strip . T.pack <$> readLine terminal
