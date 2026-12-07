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
import Wasp.Cli.Console.Internal.OutputStyle (OutputStyle (..), renderInOutputStyle)
import Wasp.Cli.Console.Internal.Shell (InteractiveTerminal, getShell, putStrFlush, readLine)
import Wasp.Cli.Console.Prompter (IsOption (..), Prompter (Prompter))
import qualified Wasp.Cli.Console.Prompter as Prompter
import qualified Wasp.Util.TextStyle as TextStyle

makeTerminalPrompter :: OutputStyle -> InteractiveTerminal -> Prompter
makeTerminalPrompter outputStyle interactiveTerminal =
  Prompter
    { Prompter.askForInput = askForInput outputStyle interactiveTerminal,
      Prompter.askForRequiredInput = askForRequiredInput outputStyle interactiveTerminal,
      Prompter.askForConfirmation = askForConfirmation outputStyle interactiveTerminal,
      Prompter.askToChoose = askToChoose outputStyle interactiveTerminal
    }

askForRequiredInput :: OutputStyle -> InteractiveTerminal -> String -> IO String
askForRequiredInput outputStyle terminal question = repeatIfNull outputStyle terminal $ askForInput outputStyle terminal question

-- | Asks a yes/no question. Only "y" or "yes" (case-insensitive) count as yes.
askForConfirmation :: OutputStyle -> InteractiveTerminal -> String -> IO Bool
askForConfirmation outputStyle terminal question = do
  answer <- askForInput outputStyle terminal (question <> " [y/N]")
  return $ map toLower answer `elem` ["y", "yes"]

askToChoose :: forall o. (IsOption o) => OutputStyle -> InteractiveTerminal -> String -> NonEmpty o -> IO o
askToChoose _ _ _ (singleOption :| []) = return singleOption
askToChoose outputStyle terminal question options = do
  putPromptLine terminal $ renderInOutputStyle outputStyle $ TextStyle.applyStyles [TextStyle.Bold] question
  putPromptLine terminal $ renderInOutputStyle outputStyle showIndexedOptions
  answer <- prompt outputStyle terminal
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
      putPromptLine terminal $ renderInOutputStyle outputStyle $ TextStyle.applyStyles [TextStyle.Red] "Invalid selection. Type the name or the index of the option."
      askToChoose outputStyle terminal question options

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

askForInput :: OutputStyle -> InteractiveTerminal -> String -> IO String
askForInput outputStyle terminal question = do
  putStrFlush (getShell terminal) $ renderInOutputStyle outputStyle $ TextStyle.applyStyles [TextStyle.Bold] question
  prompt outputStyle terminal

repeatIfNull :: (Foldable t) => OutputStyle -> InteractiveTerminal -> IO (t a) -> IO (t a)
repeatIfNull outputStyle terminal action = repeatUntil outputStyle terminal null "This field cannot be empty." action

repeatUntil :: OutputStyle -> InteractiveTerminal -> (a -> Bool) -> String -> IO a -> IO a
repeatUntil outputStyle terminal predicate errorMessage action = do
  result <- action
  if predicate result
    then do
      putPromptLine terminal $ renderInOutputStyle outputStyle $ TextStyle.applyStyles [TextStyle.Red] errorMessage
      repeatUntil outputStyle terminal predicate errorMessage action
    else return result

-- | Prompts for the user's answer and reads it.. Reaching the end of input
-- while waiting for an answer (Ctrl+D) throws an error 'isPromptInputEOF'
-- recognizes.
prompt :: OutputStyle -> InteractiveTerminal -> IO String
prompt outputStyle terminal = do
  let shell = getShell terminal
  putStrFlush shell $ renderInOutputStyle outputStyle $ TextStyle.applyStyles [TextStyle.Yellow] " ▸ "
  T.unpack . T.strip . T.pack <$> readLine shell

putPromptLine :: InteractiveTerminal -> String -> IO ()
putPromptLine terminal line = putStrFlush (getShell terminal) $ line <> "\n"
