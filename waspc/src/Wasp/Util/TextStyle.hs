module Wasp.Util.TextStyle
  ( Style (..),
    styleCode,
    applyStyles,
    getAnsiCodeFor,
    ansiEscapeCode,
    ansiResetAllCode,
    styleText,
    styleTitle,
    styleStrong,
    styleSubtle,
    styleInfo,
    styleSuccess,
    styleError,
    styleWarning,
    stripStyles,
  )
where

import Data.List (stripPrefix)

-- | Applies the Wasp CLI standardized code styling to a string.
styleCode :: String -> String
styleCode "" = ""
styleCode str = ansiEscapeCode ++ getAnsiCodeFor Bold ++ str ++ ansiEscapeCode ++ ansiResetBoldDimCode

-- | Applies the Wasp CLI standardized text styling to a string. Currently, this
-- is a no-op, but it exists for future-proofing. And to make consecutive calls
-- to styleCode and styleText look similar.
styleText :: String -> String
styleText = id

styleTitle :: String -> String
styleTitle = applyStyles [Bold]

-- | For text that matters more than the text around it.
styleStrong :: String -> String
styleStrong = applyStyles [Bold]

-- | For text that matters less than the text around it.
styleSubtle :: String -> String
styleSubtle = applyStyles [Grey]

styleInfo :: String -> String
styleInfo = applyStyles [Yellow]

styleSuccess :: String -> String
styleSuccess = applyStyles [Green]

styleError :: String -> String
styleError = applyStyles [Red]

styleWarning :: String -> String
styleWarning = applyStyles [Magenta]

-- | Removes everything that the functions in this module add, so that only
-- the text is left. For output that isn't shown in a terminal.
--
-- It can't tell this module's codes from the same kind of codes that another
-- program wrote into the text, so those go too.
stripStyles :: String -> String
stripStyles "" = ""
stripStyles text@(character : afterCharacter) = case stripPrefix ansiControlSequenceIntroducer text of
  Just afterIntroducer -> stripStyles $ drop 1 $ dropWhile (not . isFinalCharacter) afterIntroducer
  Nothing -> character : stripStyles afterCharacter
  where
    ansiControlSequenceIntroducer = ansiEscapeCode ++ "["
    isFinalCharacter c = c >= '@' && c <= '~'

data Style
  = Black
  | Red
  | Green
  | Yellow
  | Blue
  | Magenta
  | Cyan
  | White
  | Grey
  | BlackBg
  | RedBg
  | GreenBg
  | YellowBg
  | BlueBg
  | MagentaBg
  | CyanBg
  | WhiteBg
  | Bold
  | Underline
  | Blink
  deriving (Show, Eq)

-- | Given a string, returns decorated string that when printed in terminal
-- will have same content as original string but will also exhibit specified styles.
applyStyles :: [Style] -> String -> String
applyStyles [] str = str
applyStyles _ "" = ""
applyStyles styles str = foldl' applyStyle str styles ++ ansiEscapeCode ++ ansiResetAllCode
  where
    applyStyle s style = ansiEscapeCode ++ getAnsiCodeFor style ++ s

getAnsiCodeFor :: Style -> String
getAnsiCodeFor Black = "[30m"
getAnsiCodeFor Red = "[31m"
getAnsiCodeFor Green = "[32m"
getAnsiCodeFor Yellow = "[33m"
getAnsiCodeFor Blue = "[34m"
getAnsiCodeFor Magenta = "[35m"
getAnsiCodeFor Cyan = "[36m"
getAnsiCodeFor White = "[37m"
getAnsiCodeFor Grey = "[90m"
getAnsiCodeFor BlackBg = "[40m"
getAnsiCodeFor RedBg = "[41m"
getAnsiCodeFor GreenBg = "[42m"
getAnsiCodeFor YellowBg = "[43m"
getAnsiCodeFor BlueBg = "[44m"
getAnsiCodeFor MagentaBg = "[45m"
getAnsiCodeFor CyanBg = "[46m"
getAnsiCodeFor WhiteBg = "[47m"
getAnsiCodeFor Bold = "[1m"
getAnsiCodeFor Underline = "[4m"
getAnsiCodeFor Blink = "[5m" -- Blink does not work in all terminal emulators (e.g. on mac in iTerm2).

ansiEscapeCode :: String
ansiEscapeCode = "\ESC"

ansiResetAllCode :: String
ansiResetAllCode = "[0m"

ansiResetBoldDimCode :: String
ansiResetBoldDimCode = "[22m"
