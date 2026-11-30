module Wasp.Cli.Console.Internal.TerminalPrompter
  ( InteractiveTerminal,
    getInteractiveTerminal,
    isPromptInputEOF,
    makeTerminalPrompter,
    tryGettingConfirmation,
    tryGettingConfirmationWithTimeout,
    ConfirmationError (..),
  )
where

import Control.Applicative ((<|>))
import Data.Char (toLower)
import Data.Foldable (find)
import Data.Function ((&))
import Data.Functor ((<&>))
import Data.List (intercalate)
import Data.List.NonEmpty (NonEmpty ((:|)))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import System.IO (hFlush, hIsTerminalDevice, stdin, stdout)
import System.IO.Error (ioeGetHandle, isEOFError)
import System.Timeout (timeout)
import Text.Read (readMaybe)
import Wasp.Cli.Console.Internal.Terminal (Terminal)
import Wasp.Cli.Console.Prompter (IsOption (..), Prompter (Prompter))
import qualified Wasp.Cli.Console.Prompter as Prompter
import qualified Wasp.Util.TextStyle as TextStyle

-- This is the only way to get an interactive terminal.
-- The caller can decide what to do if they can't get one: fail with a way to
-- pass the answers as arguments, skip the question, etc.
getInteractiveTerminal :: Terminal -> IO (Maybe InteractiveTerminal)
getInteractiveTerminal terminal = do
  isTerminal <- hIsTerminalDevice stdin
  return $
    if isTerminal
      -- If you change the terminal here, change it in `isPromptInputEOF` too.
      then Just $ InteractiveTerminal terminal
      else Nothing

-- | True for an error caused by the user ending an input (Ctrl+D) while a
-- prompt is waiting for an answer.
isPromptInputEOF :: IOError -> Bool
-- If you change the terminal here, change it in `getInteractiveTerminal` too.
isPromptInputEOF e = isEOFError e && ioeGetHandle e == Just stdin

newtype InteractiveTerminal = InteractiveTerminal Terminal

makeTerminalPrompter :: InteractiveTerminal -> Prompter
makeTerminalPrompter interactiveTerminal =
  Prompter
    { Prompter.askForInput = askForInput interactiveTerminal,
      Prompter.askForRequiredInput = askForRequiredInput interactiveTerminal,
      Prompter.askForConfirmation = askForConfirmation interactiveTerminal,
      Prompter.askToChoose = askToChoose interactiveTerminal
    }

askForRequiredInput :: InteractiveTerminal -> String -> IO String
askForRequiredInput terminal question = repeatIfNull terminal $ askForInput terminal question

-- | Asks a yes/no question. Only "y" or "yes" (case-insensitive) count as yes.
askForConfirmation :: InteractiveTerminal -> String -> IO Bool
askForConfirmation terminal question = do
  answer <- askForInput terminal (question <> " [y/N]")
  return $ map toLower answer `elem` ["y", "yes"]

askToChoose :: forall o. (IsOption o) => InteractiveTerminal -> String -> NonEmpty o -> IO o
askToChoose _ _ (singleOption :| []) = return singleOption
askToChoose terminal question options = do
  putStrFlush terminal $ TextStyle.applyStyles [TextStyle.Bold] question <> "\n"
  putStrFlush terminal $ showIndexedOptions <> "\n"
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
      putStrFlush terminal $ TextStyle.applyStyles [TextStyle.Red] "Invalid selection. Type the name or the index of the option." <> "\n"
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
  putStrFlush terminal $ TextStyle.applyStyles [TextStyle.Bold] question
  prompt terminal

tryGettingConfirmation :: Prompter -> String -> String -> IO (Either ConfirmationError ())
tryGettingConfirmation prompter message requiredAnswer =
  prompter.askForInput message <&> \actualAnswer ->
    if actualAnswer == requiredAnswer
      then Right ()
      else Left $ WrongAnswer actualAnswer

tryGettingConfirmationWithTimeout :: Prompter -> String -> String -> Int -> IO (Either ConfirmationError ())
tryGettingConfirmationWithTimeout prompter message requiredAnswer timeoutSeconds =
  timeout timeoutMicroseconds (tryGettingConfirmation prompter message requiredAnswer)
    <&> fromMaybe (Left Timeout)
  where
    timeoutMicroseconds = timeoutSeconds * 10 ^ (6 :: Int)

data ConfirmationError = Timeout | WrongAnswer String

repeatIfNull :: (Foldable t) => InteractiveTerminal -> IO (t a) -> IO (t a)
repeatIfNull terminal action = repeatUntil terminal null "This field cannot be empty." action

repeatUntil :: InteractiveTerminal -> (a -> Bool) -> String -> IO a -> IO a
repeatUntil terminal predicate errorMessage action = do
  result <- action
  if predicate result
    then do
      putStrFlush terminal $ TextStyle.applyStyles [TextStyle.Red] errorMessage <> "\n"
      repeatUntil terminal predicate errorMessage action
    else return result

-- | Prompts for the user's answer and reads it.. Reaching the end of input
-- while waiting for an answer (Ctrl+D) throws an error 'isPromptInputEOF'
-- recognizes.
prompt :: InteractiveTerminal -> IO String
prompt terminal = do
  putStrFlush terminal $ TextStyle.applyStyles [TextStyle.Yellow] " ▸ "
  T.unpack . T.strip . T.pack <$> readLine terminal

-- Explicit flush ensures prompt messages are printed immediately on all systems.
putStrFlush :: InteractiveTerminal -> String -> IO ()
putStrFlush (InteractiveTerminal _) msg = do
  putStr msg
  hFlush stdout

readLine :: InteractiveTerminal -> IO String
readLine (InteractiveTerminal _) = getLine
