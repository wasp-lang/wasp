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
import Wasp.Cli.Console.Internal.OutputStyle (getOutputStyle, renderInOutputStyle)
import Wasp.Cli.Console.Prompter (IsOption (..), Prompter (Prompter))
import Wasp.Cli.Console.Prompter qualified as Prompter
import Wasp.Cli.Shell (Shell, getCapabilities, putStrFlush, readLine)
import Wasp.Cli.Shell.Capabilities (Capabilities (..))
import Wasp.Util.IO.Process (OutputStream (..))
import Wasp.Util.TextStyle qualified as TextStyle

-- This is the only way to get a terminal prompter.
-- The caller can decide what to do if they can't get one: fail with a way to
-- pass the answers as arguments, skip the question, etc.
makeTerminalPrompter :: Shell -> Maybe Prompter
makeTerminalPrompter shell
  | (getCapabilities shell).canPrompt =
      Just
        Prompter
          { Prompter.askForInput = askForInput shell,
            Prompter.askForRequiredInput = askForRequiredInput shell,
            Prompter.askForConfirmation = askForConfirmation shell,
            Prompter.askToChoose = askToChoose shell
          }
  | otherwise = Nothing

askForRequiredInput :: Shell -> String -> IO String
askForRequiredInput shell question = repeatIfNull shell $ askForInput shell question

-- | Asks a yes/no question. Only "y" or "yes" (case-insensitive) count as yes.
askForConfirmation :: Shell -> String -> IO Bool
askForConfirmation shell question = do
  answer <- askForInput shell (question <> " [y/N]")
  return $ map toLower answer `elem` ["y", "yes"]

askToChoose :: forall o. (IsOption o) => Shell -> String -> NonEmpty o -> IO o
askToChoose _ _ (singleOption :| []) = return singleOption
askToChoose shell question options = do
  putPromptLine shell $ TextStyle.applyStyles [TextStyle.Bold] question
  putPromptLine shell showIndexedOptions
  answer <- prompt shell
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
      putPromptLine shell $ TextStyle.applyStyles [TextStyle.Red] "Invalid selection. Type the name or the index of the option."
      askToChoose shell question options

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

askForInput :: Shell -> String -> IO String
askForInput shell question = do
  putPromptText shell $ TextStyle.applyStyles [TextStyle.Bold] question
  prompt shell

repeatIfNull :: (Foldable t) => Shell -> IO (t a) -> IO (t a)
repeatIfNull shell action = repeatUntil shell null "This field cannot be empty." action

repeatUntil :: Shell -> (a -> Bool) -> String -> IO a -> IO a
repeatUntil shell predicate errorMessage action = do
  result <- action
  if predicate result
    then do
      putPromptLine shell $ TextStyle.applyStyles [TextStyle.Red] errorMessage
      repeatUntil shell predicate errorMessage action
    else return result

-- | Prompts for the user's answer and reads it.. Reaching the end of input
-- while waiting for an answer (Ctrl+D) throws 'PromptInputEnded'.
prompt :: Shell -> IO String
prompt shell = do
  putPromptText shell $ TextStyle.applyStyles [TextStyle.Yellow] " ▸ "
  T.unpack . T.strip . T.pack <$> readLine shell

putPromptLine :: Shell -> String -> IO ()
putPromptLine shell line = putPromptText shell $ line <> "\n"

-- The prompts are written to stdout.
putPromptText :: Shell -> String -> IO ()
putPromptText shell = putStrFlush shell . renderInOutputStyle (getOutputStyle shell Stdout)
